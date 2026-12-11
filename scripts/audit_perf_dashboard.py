# SPDX-License-Identifier: Apache-2.0
"""Periodic (every 100 commits) performance dashboard anomaly & parity auditor.

Advisory pass over ``docs/reports/perf-history.json`` that flags anything
that "sticks out / is off":

* 100-commit cadence gate (``--cadence-commits``; ``FRESH`` / ``DUE``).
* A1 — suspiciously tiny / impossible ratios (``< 0.05x``, ``CRITICAL``).
* A2 — paired native baseline drift vs canonical Temurin native
  (``> 4.0x`` / ``< 0.25x``, ``WARNING`` / ``CRITICAL``).
* A3 — severe laggard outliers (warm ``> 10x`` / cold ``> 25x``) with
  exact geometric-mean leverage (what the backend warm geomean would
  drop to if the cell reached ``2.0x`` / ``1.0x``).
* A4 — cross-JVM divergence (GraalVM / Temurin ``> 1.75x`` / ``< 0.55x``).
* A5 — snapshot-over-snapshot cell jumps (``>= +25%`` regression /
  ``<= -50%`` drop vs the previous snapshot).
* A6 — missing suite / speed-tier / cell coverage slots (39 canonical
  cells across backends; all nine NoFib speed slots).

Advisory by default: exits ``0`` and reports counts even when anomalies
are found (CI can verify the auditor runs cleanly before repaired JSONs
are ingested). ``--fail-on-critical`` turns ``CRITICAL`` findings into
exit ``1``; ``--enforce-cadence`` turns a ``DUE`` audit into exit ``2``.
``--write-report`` writes the JSON receipt and the Markdown report.
"""

from __future__ import annotations

import argparse
import datetime
import json
import math
import re
import subprocess
import sys
from pathlib import Path

try:
    from scripts.perf_dashboard import (
        backend_has_canonical_accept,
        compute_compiler_epoch,
        stale_ab_experiments,
        validate_ab_epoch_metadata,
    )
except ImportError:
    from perf_dashboard import (  # type: ignore[no-redef]
        backend_has_canonical_accept,
        compute_compiler_epoch,
        stale_ab_experiments,
        validate_ab_epoch_metadata,
    )

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
DEFAULT_AUDIT_JSON = ROOT / "docs" / "reports" / "perf-dashboard-audit.json"
DEFAULT_REPORT_MD = ROOT / "docs" / "reports" / "PERF-DASHBOARD-AUDIT.md"
DEFAULT_DASHBOARD_MD = ROOT / "docs" / "reports" / "PERF-DASHBOARD.md"
DEFAULT_FLAG_REGISTRY = (
    ROOT / "docs" / "reports" / "flag-sprawl-registry.json")

CADENCE_COMMITS_DEFAULT = 100

A1_TINY_RATIO = 0.05
A2_DRIFT_HI = 4.0
A2_DRIFT_LO = 0.25
A2_CRITICAL_HI = 10.0
A2_CRITICAL_LO = 0.1
A3_WARM_LAGGARD = 10.0
A3_COLD_LAGGARD = 25.0
A3_LEVERAGE_TARGETS = (2.0, 1.0)
A4_DIVERGE_HI = 1.75
A4_DIVERGE_LO = 0.55
A4_WARN_HI = 2.0
A4_WARN_LO = 0.5
A5_REGRESS_PCT = 25.0
A5_DROP_PCT = -50.0

# (backend id, warm ratio, warm ms, warm native, cold ratio, cold ms, cold native)
BACKEND_CELLS: tuple[tuple[str, str, str, str, str, str, str], ...] = (
    ("temurin", "warm_ratio", "jvm_warm_ms", "native_warm_ms",
     "cold_ratio", "jvm_cold_ms", "native_cold_ms"),
    ("graalvm", "graalvm_warm_ratio", "graalvm_warm_ms",
     "graalvm_warm_native_ms", "graalvm_cold_ratio", "graalvm_cold_ms",
     "graalvm_cold_native_ms"),
    ("clr_net10", "clr_net10_warm_ratio", "clr_net10_warm_ms",
     "clr_net10_warm_native_ms", "clr_net10_cold_ratio", "clr_net10_cold_ms",
     "clr_net10_cold_native_ms"),
    ("wasmgc_wasmtime47", "wasmgc_wasmtime47_warm_ratio",
     "wasmgc_wasmtime47_warm_ms", "wasmgc_wasmtime47_warm_native_ms",
     "wasmgc_wasmtime47_cold_ratio", "wasmgc_wasmtime47_cold_ms",
     "wasmgc_wasmtime47_cold_native_ms"),
    ("llvm_phaseb", "llvm_phaseb_warm_ratio", "llvm_phaseb_warm_ms",
     "llvm_phaseb_warm_native_ms", "llvm_phaseb_cold_ratio",
     "llvm_phaseb_cold_ms", "llvm_phaseb_cold_native_ms"),
)

NOFIB_SLOTS: tuple[str, ...] = (
    "nofib_summary",
    "nofib_norm_summary",
    "nofib_slow_summary",
    "graal_nofib_summary",
    "graal_nofib_norm_summary",
    "graal_nofib_slow_summary",
    "clr_nofib_summary",
    "wasmgc_nofib_summary",
    "llvm_phaseb_nofib_summary",
)

# --------------------------------------------------------------------------
# INV-TEST-004: unprovenanced non-JVM ratios in head-to-head claims (A7).
#
# Hand-emitted synthetic benchmark kernel corpora (fingerprints below)
# must NEVER appear as comparable head-to-head `.hs`-compiler ratios —
# and neither may ANY other non-JVM (CLR/R2R/NativeAOT/LLVM/WasmGC)
# cell, backend summary, or NoFib scaling row that lacks cryptographic
# same-source `.hs` provenance (``provenance_mode ==
# canonical-hs-pipeline`` with a valid ``canonical_source_sha256``).
# Historical pre-gate snapshots stored plain synthetic floats (e.g.
# ``tak: 1.44e-06 ms``, ``LLVM Phase B: 0.79x``, ``Wasmtime 47:
# 0.46x``) with no emitter fingerprints at all, so the detector fires
# on provenance, not on markers: any snapshot with live non-JVM
# head-to-head data and no canonical ``accept`` provenance is an
# INV-TEST-004 audit violation (CRITICAL), across EVERY snapshot in
# the ledger and every rendered head-to-head line in
# ``PERF-DASHBOARD.md``. Snapshots whose non-JVM numbers live only in
# ``synthetic_kernel_archive`` are clean by construction.
# --------------------------------------------------------------------------

HAND_EMITTER_MARKERS: tuple[str, ...] = (
    "WasmGcLiveWasiEmitter",
    "LlvmPhaseBExpandedCorpus",
    "ClrLiveKernels",
    "LiveWasiEmitter",
    "LiveKernels",
    "ExpandedCorpus",
    "LiveBenchCorpus",
)

# Backend -> summary keys holding comparable head-to-head ratios.
_A7_BACKEND_SUMMARY_KEYS: dict[str, tuple[str, ...]] = {
    "clr_net10": ("clr_net10_warm", "clr_net10_cold"),
    "clr_r2r": ("clr_r2r_cold",),
    "clr_nativeaot": ("clr_nativeaot_warm", "clr_nativeaot_cold"),
    "llvm_phaseb": ("llvm_phaseb_warm", "llvm_phaseb_cold"),
    "wasmgc_wasmtime47": ("wasmgc_wasmtime47_warm", "wasmgc_wasmtime47_cold"),
}

_A7_BACKEND_NOFIB_SLOTS: dict[str, tuple[str, ...]] = {
    "clr_net10": ("clr_nofib_summary",),
    "llvm_phaseb": ("llvm_phaseb_nofib_summary",),
    "wasmgc_wasmtime47": ("wasmgc_nofib_summary",),
}


_MARKER_RE = re.compile(
    "(?=(" + "|".join(re.escape(m) for m in HAND_EMITTER_MARKERS) + "))")


def snapshot_markers(snapshot: dict) -> list[str]:
    """Hand-emitter fingerprints present anywhere in a snapshot."""
    try:
        blob = json.dumps(snapshot, sort_keys=True, default=str)
    except (TypeError, ValueError):
        blob = str(snapshot)
    # Single-pass lookahead scan (was one full substring pass per
    # marker). The lookahead captures at every position without
    # consuming, so overlapping fingerprints (``LiveKernels`` inside
    # ``ClrLiveKernels``, ``ExpandedCorpus`` inside
    # ``LlvmPhaseBExpandedCorpus``) are all reported exactly like the
    # naive per-marker ``in`` checks.
    return sorted(set(_MARKER_RE.findall(blob)))


NON_JVM_AUDIT_BACKENDS: tuple[str, ...] = (
    "clr_net10",
    "clr_r2r",
    "clr_nativeaot",
    "llvm_phaseb",
    "wasmgc_wasmtime47",
)


def live_nonjvm_detail(snapshot: dict) -> dict[str, dict[str, object]]:
    """Live non-JVM head-to-head data per backend.

    Returns ``{backend: {"cells": <count>, "summaries": [...]}}`` for
    backends with live per-cell ratios or live bench/NoFib summary
    slots. Archived (``synthetic_kernel_archive``) data is not live.
    """
    detail: dict[str, dict[str, object]] = {}
    if not isinstance(snapshot, dict):
        return detail
    cells = snapshot.get("cells")
    if not isinstance(cells, dict):
        cells = {}
    # Single-pass over cells for every backend (was one full cell pass
    # per backend).
    warm_keys = {b: f"{b}_warm_ratio" for b in NON_JVM_AUDIT_BACKENDS}
    cold_keys = {b: f"{b}_cold_ratio" for b in NON_JVM_AUDIT_BACKENDS}
    live_counts: dict[str, int] = {b: 0 for b in NON_JVM_AUDIT_BACKENDS}
    for entry in cells.values():
        if not isinstance(entry, dict):
            continue
        get = entry.get
        for backend in NON_JVM_AUDIT_BACKENDS:
            if (_finite_positive(get(warm_keys[backend])) is not None
                    or _finite_positive(get(cold_keys[backend])) is not None):
                live_counts[backend] += 1
    for backend in NON_JVM_AUDIT_BACKENDS:
        live_slots: list[str] = []
        for key in (_A7_BACKEND_SUMMARY_KEYS.get(backend, ())
                    + _A7_BACKEND_NOFIB_SLOTS.get(backend, ())):
            summary = snapshot.get(key)
            if not isinstance(summary, dict):
                continue
            if _finite_positive(summary.get("geomean_ratio")) is not None:
                live_slots.append(key)
                continue
            benchmarks = summary.get("benchmarks")
            if isinstance(benchmarks, dict) and benchmarks:
                live_slots.append(key)
        if live_counts[backend] or live_slots:
            detail[backend] = {"cells": live_counts[backend],
                               "summaries": live_slots}
    return detail


def detect_inv_test_004_provenance(snapshot: dict) -> list[dict]:
    """A7 — unprovenanced non-JVM ratios in head-to-head claims.

    ``CRITICAL`` for every non-JVM backend with live cells/summaries
    but no canonical ``accept`` provenance (INV-TEST-004 fires on
    provenance, not on emitter markers: pre-gate synthetic floats carry
    no fingerprints). Fully quarantined or canonically provenanced
    snapshots are clean.
    """
    findings: list[dict] = []
    if not isinstance(snapshot, dict):
        return findings
    markers = snapshot_markers(snapshot)
    detail = live_nonjvm_detail(snapshot)
    if not detail:
        return findings
    for backend, info in detail.items():
        if backend_has_canonical_accept(snapshot, backend):
            continue
        parts: list[str] = []
        if info["cells"]:
            parts.append(f"{info['cells']} live cell(s)")
        if info["summaries"]:
            parts.append(f"live summaries {info['summaries']}")
        findings.append({
            "detector": "A7",
            "severity": "CRITICAL",
            "cell": "*",
            "backend": backend,
            "mode": "warm+cold",
            "markers": markers,
            "message": (
                f"INV-TEST-004: unprovenanced non-JVM head-to-head "
                f"data on {backend} ({'; '.join(parts)}) with no "
                f"canonical-hs-pipeline accept provenance "
                f"(markers {markers}): synthetic/unprovenanced ratios "
                f"must live under synthetic_kernel_archive, never in "
                f"the canonical head-to-head table"
            ),
        })
    return findings


def detect_inv_test_004_history(history: dict) -> list[dict]:
    """A7 across EVERY snapshot in the ledger (``CRITICAL`` each)."""
    findings: list[dict] = []
    if not isinstance(history, dict):
        return findings
    for snapshot in history.get("snapshots", []) or []:
        if not isinstance(snapshot, dict):
            continue
        for finding in detect_inv_test_004_provenance(snapshot):
            scoped = dict(finding)
            scoped["cell"] = f"{snapshot.get('id')}:*"
            scoped["snapshot"] = snapshot.get("id")
            findings.append(scoped)
    return findings


# Numeric ``Nx`` ratio cells (``0.46x``, ``1.25e+07x``).
_MD_RATIO_RE = re.compile(r"\d[\d,]*(?:\.\d+)?(?:[eE][+-]?\d+)?x\b")

# Plain numeric ``ms`` cells (``0.195``, ``1.44e-06``).
_MD_PLAIN_NUM_RE = re.compile(r"^[+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?$")


# Summary-table column index (1-based cell) -> owning non-JVM backend.
_MD_SUMMARY_COL_BACKENDS: tuple[tuple[int, str], ...] = (
    (4, "clr_net10"),
    (5, "clr_net10"),
    (6, "clr_r2r"),
    (7, "clr_nativeaot"),
    (8, "llvm_phaseb"),
    (9, "wasmgc_wasmtime47"),
)

# Matched-table row label -> owning non-JVM backend.
_MD_MATCHED_LABEL_BACKENDS: tuple[tuple[str, str], ...] = (
    ("CoreCLR 10", "clr_net10"),
    ("CoreCLR 10 R2R", "clr_r2r"),
    ("NativeAOT", "clr_nativeaot"),
    ("LLVM Phase B", "llvm_phaseb"),
    ("Wasmtime 47", "wasmgc_wasmtime47"),
)

# NoFib scaling ``best input/ms`` tokens -> owning non-JVM backend.
_MD_SCALING_BEST_TOKENS: tuple[tuple[str, str], ...] = (
    ("LLVM", "llvm_phaseb"),
    ("Phase B", "llvm_phaseb"),
    ("Wasmtime", "wasmgc_wasmtime47"),
    ("WasmGC", "wasmgc_wasmtime47"),
    ("CoreCLR", "clr_net10"),
)


def _md_quarantined_backends(history: dict) -> set[str]:
    """Non-JVM backends with NO canonical accept anywhere in history."""
    authorized: set[str] = set()
    if isinstance(history, dict):
        for snapshot in history.get("snapshots", []) or []:
            if not isinstance(snapshot, dict):
                continue
            for backend in NON_JVM_AUDIT_BACKENDS:
                if backend_has_canonical_accept(snapshot, backend):
                    authorized.add(backend)
    return set(NON_JVM_AUDIT_BACKENDS) - authorized


def detect_inv_test_004_markdown(
    md_text: str, history: dict
) -> list[dict]:
    """A7 — synthetic/unprovenanced ratios leaked into rendered tables.

    Scans the head-to-head sections of ``PERF-DASHBOARD.md`` (the
    multi-backend summary table, the matched-cells table, and the
    NoFib fast/norm/slow scaling tables): any numeric non-JVM cell or
    non-JVM ``best input/ms`` winner on a backend with no canonical
    ``accept`` provenance is ``CRITICAL``. The quarantine archive
    section is out of scope by design (it preserves history).
    """
    findings: list[dict] = []
    if not isinstance(md_text, str) or not md_text:
        return findings
    quarantined = _md_quarantined_backends(history)
    if not quarantined:
        return findings
    ratio_re = _MD_RATIO_RE
    plain_re = _MD_PLAIN_NUM_RE
    section: str | None = None
    spider = False
    for lineno, line in enumerate(md_text.splitlines(), start=1):
        stripped = line.strip()
        if stripped.startswith("## Multi-backend summary"):
            section, spider = "summary", False
            continue
        if stripped.startswith("## Matched-cells head-to-head"):
            section, spider = "matched", False
            continue
        if stripped.startswith("### Category spider"):
            spider = section == "matched"
            continue
        if stripped.startswith("## NoFib input-size / time scaling") \
                or stripped.startswith("### NoFib"):
            section, spider = "scaling", False
            continue
        if stripped.startswith("## "):
            section, spider = None, False
            continue
        if stripped.startswith("### "):
            spider = False
            if section == "scaling":
                section = None
            continue
        if section is None or not line.startswith("| "):
            continue
        parts = line.split("|")
        if section == "summary":
            # Data rows start with a backticked snapshot id; the header
            # (``| Snapshot | ...``) and separator lines are skipped.
            if len(parts) < 11 or not parts[1].strip().startswith("`"):
                continue
            leaked: list[str] = []
            for index, backend in _MD_SUMMARY_COL_BACKENDS:
                if index >= len(parts) or backend not in quarantined:
                    continue
                if ratio_re.search(parts[index]):
                    leaked.append(backend)
            if leaked:
                findings.append({
                    "detector": "A7",
                    "severity": "CRITICAL",
                    "cell": f"PERF-DASHBOARD.md:{lineno}",
                    "backend": ",".join(sorted(set(leaked))),
                    "mode": "rendered-summary",
                    "message": (
                        f"INV-TEST-004: rendered multi-backend summary "
                        f"row leaks synthetic/unprovenanced ratios on "
                        f"{sorted(set(leaked))} "
                        f"(PERF-DASHBOARD.md:{lineno}): head-to-head "
                        f"cells must render "
                        f"n/a (pending canonical .hs compile — "
                        f"INV-TEST-004)"
                    ),
                })
        elif section == "matched" and spider:
            if len(parts) < 7:
                continue
            category = parts[1].strip()
            if (not category or category == "Category"
                    or set(category) <= {"-", ":", " "}):
                continue
            leaked = [backend for index, backend in (
                (4, "clr_net10"), (5, "llvm_phaseb"),
                (6, "wasmgc_wasmtime47"))
                if backend in quarantined and ratio_re.search(parts[index])]
            if leaked:
                findings.append({
                    "detector": "A7",
                    "severity": "CRITICAL",
                    "cell": f"PERF-DASHBOARD.md:{lineno}",
                    "backend": ",".join(sorted(set(leaked))),
                    "mode": "rendered-spider",
                    "message": (
                        f"INV-TEST-004: rendered Category-spider row "
                        f"for {category} leaks synthetic/unprovenanced "
                        f"ratios on {sorted(set(leaked))} "
                        f"(PERF-DASHBOARD.md:{lineno}): head-to-head "
                        f"cells must render "
                        f"n/a (pending canonical .hs compile — "
                        f"INV-TEST-004)"
                    ),
                })
        elif section == "matched":
            if len(parts) < 6:
                continue
            label = parts[1].strip()
            if not label or set(label) <= {"-", ":", " "}:
                continue
            if label in ("Backend",):
                continue
            for wanted, backend in _MD_MATCHED_LABEL_BACKENDS:
                if (label == wanted and backend in quarantined
                        and (ratio_re.search(parts[2])
                             or ratio_re.search(parts[3]))):
                    findings.append({
                        "detector": "A7",
                        "severity": "CRITICAL",
                        "cell": f"PERF-DASHBOARD.md:{lineno}",
                        "backend": backend,
                        "mode": "rendered-matched",
                        "message": (
                            f"INV-TEST-004: rendered matched-cells row "
                            f"for {wanted} leaks a synthetic/unprovenanced "
                            f"ratio (PERF-DASHBOARD.md:{lineno}): "
                            f"head-to-head cells must render "
                            f"n/a (pending canonical .hs compile — "
                            f"INV-TEST-004)"
                        ),
                    })
        elif section == "scaling":
            if len(parts) != 11:
                continue
            program = parts[1].strip()
            if (not program or program == "program"
                    or set(program) <= {"-", ":", " "}):
                continue
            leaked_cells: list[str] = []
            for index, backend in ((6, "clr_net10"),
                                   (7, "wasmgc_wasmtime47"),
                                   (8, "llvm_phaseb")):
                if (backend in quarantined
                        and plain_re.match(parts[index].strip())):
                    leaked_cells.append(backend)
            best = parts[9]
            best_leak = sorted({
                backend for token, backend in _MD_SCALING_BEST_TOKENS
                if backend in quarantined and token in best
            })
            if leaked_cells or best_leak:
                findings.append({
                    "detector": "A7",
                    "severity": "CRITICAL",
                    "cell": f"PERF-DASHBOARD.md:{lineno}",
                    "backend": ",".join(sorted(set(
                        leaked_cells) | set(best_leak))),
                    "mode": "rendered-scaling",
                    "message": (
                        f"INV-TEST-004: rendered NoFib scaling row for "
                        f"`{program}` leaks synthetic/unprovenanced "
                        f"non-JVM data on "
                        f"{sorted(set(leaked_cells) | set(best_leak))} "
                        f"(PERF-DASHBOARD.md:{lineno}): scaling cells "
                        f"must render "
                        f"n/a (pending canonical .hs compile — "
                        f"INV-TEST-004)"
                    ),
                })
    return findings


def _finite_positive(value: object) -> float | None:
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(value) and value > 0:
        return float(value)
    return None


# --------------------------------------------------------------------------
# Wave 41 A/B CompilerEpoch staleness (detector A8).
#
# Detector A7 stays intact (INV-TEST-004 hand-emitted kernel provenance).
# A8 reports ``ab_experiments[]`` entries whose watched CompilerEpoch
# components advanced past their recorded ``compiler_epoch``
# (``stale-needs-reeval``), plus entries carrying malformed additive
# epoch metadata (the hard fail-closed refusal lives in
# ``perf_dashboard.load_history`` / ``upsert_ab_experiment``; the audit
# stays advisory and reports them as findings).
# --------------------------------------------------------------------------

def detect_stale_ab_experiments(
    history: dict,
    current_epoch: dict[str, str] | None = None,
) -> list[dict]:
    """A8 — stale or malformed ``ab_experiments[]`` epoch metadata."""
    findings: list[dict] = []
    experiments = history.get("ab_experiments", [])
    if not isinstance(experiments, list) or not experiments:
        return findings
    if current_epoch is None:
        current_epoch = compute_compiler_epoch()
    for index, entry in enumerate(experiments):
        if not isinstance(entry, dict):
            findings.append({
                "detector": "A8",
                "severity": "WARNING",
                "cell": f"ab_experiments[{index}]",
                "message": (
                    "A8: ab_experiments"
                    f"[{index}] is not an object; refusing to evaluate "
                    "its CompilerEpoch staleness"
                ),
            })
            continue
        exp_id = str(entry.get("id", f"ab_experiments[{index}]"))
        try:
            validate_ab_epoch_metadata(entry)
        except ValueError as exc:
            findings.append({
                "detector": "A8",
                "severity": "WARNING",
                "cell": exp_id,
                "message": f"A8: ab_experiment {exp_id} malformed: {exc}",
            })
            continue
        for item in stale_ab_experiments(
            {"ab_experiments": [entry]}, current_epoch
        ):
            triggers = ", ".join(item.get("reeval_triggers") or [])
            findings.append({
                "detector": "A8",
                "severity": "WARNING",
                "cell": exp_id,
                "message": (
                    f"A8: ab_experiment {exp_id} "
                    f"(verdict {item.get('verdict')}) is "
                    "stale-needs-reeval: watched epoch component(s) "
                    f"advanced past its compiler_epoch "
                    f"(triggers: {triggers}; last_eval_commit "
                    f"{item.get('last_eval_commit')}); re-run the paired "
                    "ABBA via scripts/run_ab_reeval.py"
                ),
            })
    return findings


FLAG_SPRAWL_MAX_TOTAL = 164
_FLAG_SPRAWL_BUCKETS = (
    "keep-user", "keep-diagnostic", "retire-commit-default", "retire-dead")
_FLAG_SPRAWL_KINDS = ("sysprop", "env", "compiler-flag")
# Phase-2 governance pin (w280-s5a): the keep-sets are frozen exact;
# adding or silently dropping a documented switch must update this
# pin deliberately, never drift past A9 unnoticed.
FLAG_SPRAWL_KEEP_COUNTS: dict[str, int] = {
    "keep-user": 47,
    "keep-diagnostic": 100,
}
# Toggles pruned in w263b/w278/w279 (fragment-built so this script
# itself invents no live registry row when scanned). Resurrecting
# one under any bucket is CRITICAL.
RETIRED_FLAG_NAMES: tuple[str, ...] = (
    "ghcjvm." + "fastRuntime",
    "ghcjvm.rts." + "fastRuntime",
    "ghcjvm.rts." + "xc",
    "ghcjvm." + "validator",
    "ghcjvm.codegen." + "tmc",
    "ghcjvm.w34q." + "disable",
)


def detect_flag_sprawl_retirements(registry: dict | None) -> list[dict]:
    """A9 — phase-2 retirement gate for the flag-sprawl registry.

    Any ``retire-dead`` or ``retire-commit-default`` row is
    ``CRITICAL`` regardless of production reads: phase 2 retires the
    internal toggles themselves, so no retire row may be inventoried
    (prune it; the committed default is the only behaviour).
    ``keep-user`` and ``keep-diagnostic`` rows are never flagged, but
    the registry total must stay below 165 rows and the keep-sets
    are pinned exact (``FLAG_SPRAWL_KEEP_COUNTS``). Unknown buckets
    or kinds, malformed registries, duplicate ``(kind, name)`` or
    bare-name rows, rows without a rationale or with a negative /
    non-integer ``production_reads`` — or, when present, a negative
    / non-integer ``production_mentions`` / ``test_refs`` /
    ``override_refs`` / ``hot_reads``, an empty ``default``, or a
    non-list ``defining`` — whitespace-padded name/kind/bucket,
    resurrected retired toggles (``RETIRED_FLAG_NAMES``), extra or
    non-integer summary keys, and summary counts that disagree
    with the flag rows fail closed as ``CRITICAL``. ``None`` (no
    registry supplied) is clean by construction.
    """
    findings: list[dict] = []

    def crit(cell: str, message: str) -> None:
        findings.append({
            "detector": "A9", "severity": "CRITICAL",
            "cell": cell, "message": message,
        })

    if registry is None:
        return findings
    if not isinstance(registry, dict) or not isinstance(
            registry.get("flags"), list):
        crit("flag-sprawl-registry",
             "A9: flag-sprawl registry malformed (flags must be a list); "
             "refusing to evaluate retirements")
        return findings
    seen: set[tuple[str, str]] = set()
    seen_names: set[str] = set()
    buckets: dict[str, int] = {}
    kinds: dict[str, int] = {}
    for index, entry in enumerate(registry["flags"]):
        cell = f"flags[{index}]"
        if not isinstance(entry, dict) or not all(
                isinstance(entry.get(k), str) and entry.get(k)
                for k in ("name", "kind", "bucket")):
            crit(cell, f"A9: {cell} malformed (name/kind/bucket required)")
            continue
        key = (entry["kind"], entry["name"])
        if key in seen:
            crit(entry["name"], f"A9: duplicate registry row for {key}")
        elif entry["name"] in seen_names:
            crit(entry["name"],
                 f"A9: duplicate flag name {entry['name']!r} across "
                 "kinds; registry names are globally unique")
        seen.add(key)
        seen_names.add(entry["name"])
        buckets[entry["bucket"]] = buckets.get(entry["bucket"], 0) + 1
        kinds[entry["kind"]] = kinds.get(entry["kind"], 0) + 1
        if entry["kind"] not in _FLAG_SPRAWL_KINDS:
            crit(entry["name"],
                 f"A9: unknown kind {entry['kind']!r} for "
                 f"{entry['name']}; refusing to pass unclassified row")
        rationale = entry.get("rationale")
        if not isinstance(rationale, str) or not rationale.strip():
            crit(entry["name"],
                 f"A9: {entry['name']} has no rationale; every "
                 "inventoried flag needs an owner rationale")
        reads = entry.get("production_reads")
        if (not isinstance(reads, int) or isinstance(reads, bool)
                or reads < 0):
            crit(entry["name"],
                 f"A9: {entry['name']} production_reads={reads!r} "
                 "must be a non-negative integer")
        for field in ("production_mentions", "test_refs",
                      "override_refs", "hot_reads"):
            if field in entry:
                val = entry[field]
                if (not isinstance(val, int) or isinstance(val, bool)
                        or val < 0):
                    crit(entry["name"],
                         f"A9: {entry['name']} {field}={val!r} must "
                         "be a non-negative integer")
        if any(entry[k] != entry[k].strip()
               for k in ("name", "kind", "bucket")):
            crit(entry["name"],
                 f"A9: {entry['name']!r} has whitespace-padded "
                 "name/kind/bucket; refusing to pass drift")
        if "default" in entry and (not isinstance(entry["default"], str)
                                   or not entry["default"].strip()):
            crit(entry["name"],
                 f"A9: {entry['name']} default must be a non-empty "
                 "string when present")
        if "defining" in entry and not isinstance(entry["defining"], list):
            crit(entry["name"],
                 f"A9: {entry['name']} defining must be a list "
                 "when present")
        if entry["name"] in RETIRED_FLAG_NAMES:
            crit(entry["name"],
                 f"A9: retired toggle {entry['name']} resurrected "
                 "as a registry row; pruned phase-2 toggles stay "
                 "pruned (the committed default is the behaviour)")
        if entry["bucket"] in ("retire-dead", "retire-commit-default"):
            crit(entry["name"],
                 f"A9: {entry['bucket']} row {entry['name']} must be "
                 "pruned (phase-2 retirement; the committed default "
                 "is the only behaviour)")
        elif entry["bucket"] not in _FLAG_SPRAWL_BUCKETS:
            crit(entry["name"],
                 f"A9: unknown bucket {entry['bucket']!r} for "
                 f"{entry['name']}; refusing to pass unclassified row")
    if len(registry["flags"]) > FLAG_SPRAWL_MAX_TOTAL:
        crit("flag-sprawl-registry.summary",
             f"A9: registry total {len(registry['flags'])} >= 165 "
             f"(max {FLAG_SPRAWL_MAX_TOTAL}); prune retired toggles")
    for bucket, want in FLAG_SPRAWL_KEEP_COUNTS.items():
        if buckets.get(bucket, 0) != want:
            crit(f"summary.{bucket}",
                 f"A9: summary {bucket}={buckets.get(bucket, 0)} != "
                 f"pinned keep-count {want} (keep-sets are exact; "
                 "silently dropping or adding a documented switch "
                 "must update the pin deliberately)")
    summary = registry.get("summary")
    if not isinstance(summary, dict):
        crit("flag-sprawl-registry.summary",
             "A9: registry summary missing; refusing to pass drift")
        return findings
    expected = {"total": len(registry["flags"]),
                **{b: buckets.get(b, 0) for b in _FLAG_SPRAWL_BUCKETS},
                **{k: kinds.get(k, 0) for k in _FLAG_SPRAWL_KINDS}}
    for key, want in expected.items():
        if type(summary.get(key)) is not int or summary.get(key) != want:
            crit(f"summary.{key}",
                 f"A9: summary {key}={summary.get(key)!r} != "
                 f"recomputed {want} (registry drift)")
    for key in sorted(set(summary) - set(expected)):
        crit(f"summary.{key}",
             f"A9: summary key {key!r} is not a registry count "
             "(extra summary keys are drift; refusing to pass)")
    return findings


def load_history(path: Path) -> tuple[dict, list[str]]:
    """Load and schema/integrity-check the history ledger.

    Returns ``(history, errors)``; ``errors`` is empty when the ledger is
    structurally sound. Integrity here is structural (required keys and
    types), never a judgement on measured values.
    """
    errors: list[str] = []
    try:
        history = json.loads(path.read_text(encoding="utf-8"))
    except FileNotFoundError:
        return {}, [f"history file not found: {path}"]
    except (json.JSONDecodeError, OSError) as exc:
        return {}, [f"history file unreadable: {exc}"]
    if not isinstance(history, dict):
        return {}, ["history root must be a JSON object"]
    snapshots = history.get("snapshots")
    if not isinstance(snapshots, list) or not snapshots:
        errors.append("history['snapshots'] must be a non-empty list")
        return history, errors
    for i, snap in enumerate(snapshots):
        where = f"snapshots[{i}]"
        if not isinstance(snap, dict):
            errors.append(f"{where} must be an object")
            continue
        for key in ("id", "commit", "cells"):
            if snap.get(key) is None:
                errors.append(f"{where} missing required key {key!r}")
        cells = snap.get("cells")
        if cells is not None and not isinstance(cells, dict):
            errors.append(f"{where}['cells'] must be an object")
    return history, errors


def _git_head() -> str | None:
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "HEAD"],
            capture_output=True, text=True, timeout=30, cwd=str(ROOT),
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.strip() or None


def _git_rev_list_count(since_commit: str) -> int | None:
    """``git rev-list --count <since>..HEAD``; None when unresolvable.

    Historical SHAs may be unreachable (shallow clones, rewritten history);
    that is reported as unknown, never as zero.
    """
    try:
        proc = subprocess.run(
            ["git", "rev-list", "--count", f"{since_commit}..HEAD"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT),
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    try:
        return int(proc.stdout.strip())
    except ValueError:
        return None


def load_receipt(path: Path) -> dict | None:
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (FileNotFoundError, json.JSONDecodeError, OSError):
        return None
    return data if isinstance(data, dict) else None


def cadence_status(commits: int | None, cadence: int) -> str:
    if commits is None:
        return "UNKNOWN"
    return "DUE" if commits >= cadence else "FRESH"


def compute_cadence(
    history: dict,
    receipt: dict | None,
    head: str | None,
    cadence: int = CADENCE_COMMITS_DEFAULT,
) -> dict:
    snapshots = history.get("snapshots", []) or []
    latest = snapshots[-1] if snapshots else {}
    snap_commit = latest.get("commit")
    if isinstance(snap_commit, str) and snap_commit and head is not None:
        if snap_commit == head:
            since_snapshot: int | None = 0
        else:
            since_snapshot = _git_rev_list_count(snap_commit)
    else:
        since_snapshot = None
    audited_commit = (receipt or {}).get("audited_head_commit")
    if isinstance(audited_commit, str) and audited_commit and head is not None:
        if audited_commit == head:
            since_audit: int | None = 0
        else:
            since_audit = _git_rev_list_count(audited_commit)
    elif receipt is None:
        since_audit = None
    else:
        since_audit = None
    return {
        "cadence_commits": cadence,
        "head_commit": head,
        "latest_snapshot_id": latest.get("id"),
        "latest_snapshot_commit": snap_commit,
        "audited_head_commit": audited_commit,
        "commits_since_snapshot": since_snapshot,
        "commits_since_audit": since_audit,
        "snapshot_status": cadence_status(since_snapshot, cadence),
        "audit_status": (
            "DUE" if (since_audit is None or since_audit >= cadence)
            else "FRESH"
        ),
    }


def _geomean(values: list[float]) -> float | None:
    if not values:
        return None
    return math.exp(sum(math.log(v) for v in values) / len(values))


def detect_a1_tiny_ratios(snapshot: dict) -> list[dict]:
    """A1 — suspiciously tiny / impossible ratios (``CRITICAL``)."""
    findings: list[dict] = []
    cells = snapshot.get("cells", {}) or {}
    for cell_id in sorted(cells):
        entry = cells[cell_id]
        if not isinstance(entry, dict):
            continue
        for backend, warm_key, _, _, cold_key, _, _ in BACKEND_CELLS:
            for mode, key in (("warm", warm_key), ("cold", cold_key)):
                ratio = _finite_positive(entry.get(key))
                if ratio is not None and ratio < A1_TINY_RATIO:
                    findings.append({
                        "detector": "A1",
                        "severity": "CRITICAL",
                        "cell": cell_id,
                        "backend": backend,
                        "mode": mode,
                        "ratio": ratio,
                        "message": (
                            f"{cell_id} {backend} {mode} ratio "
                            f"{ratio:.6f}x < {A1_TINY_RATIO}x: possible "
                            "handicapped-oracle or DCE artifact"
                        ),
                    })
    return findings


def detect_a2_native_drift(snapshot: dict) -> list[dict]:
    """A2 — paired native baseline drift vs canonical Temurin native."""
    findings: list[dict] = []
    cells = snapshot.get("cells", {}) or {}
    canon = BACKEND_CELLS[0]
    for cell_id in sorted(cells):
        entry = cells[cell_id]
        if not isinstance(entry, dict):
            continue
        for mode_idx, mode in ((3, "warm"), (6, "cold")):
            canon_native = _finite_positive(entry.get(canon[mode_idx]))
            if canon_native is None:
                continue
            for spec in BACKEND_CELLS[1:]:
                backend = spec[0]
                paired_native = _finite_positive(entry.get(spec[mode_idx]))
                if paired_native is None:
                    continue
                drift = paired_native / canon_native
                if drift > A2_DRIFT_HI or drift < A2_DRIFT_LO:
                    severity = (
                        "CRITICAL"
                        if (drift >= A2_CRITICAL_HI
                            or drift <= A2_CRITICAL_LO)
                        else "WARNING"
                    )
                    findings.append({
                        "detector": "A2",
                        "severity": severity,
                        "cell": cell_id,
                        "backend": backend,
                        "mode": mode,
                        "paired_native_ms": paired_native,
                        "canon_native_ms": canon_native,
                        "drift": drift,
                        "message": (
                            f"{cell_id} {backend} {mode} paired native "
                            f"{paired_native:.4f} ms vs canonical "
                            f"{canon_native:.4f} ms "
                            f"(drift {drift:.3f}x)"
                        ),
                    })
    return findings


def _backend_warm_ratios(snapshot: dict, warm_key: str) -> dict[str, float]:
    cells = snapshot.get("cells", {}) or {}
    out: dict[str, float] = {}
    for cell_id, entry in cells.items():
        if not isinstance(entry, dict):
            continue
        ratio = _finite_positive(entry.get(warm_key))
        if ratio is not None:
            out[cell_id] = ratio
    return out


def detect_a3_laggards(snapshot: dict) -> list[dict]:
    """A3 — severe laggard outliers with exact geomean leverage."""
    findings: list[dict] = []
    # Single-pass warm-ratio collection for every backend (was one full
    # cell scan per backend via `_backend_warm_ratios`).
    cells = snapshot.get("cells", {}) or {}
    warm_maps: dict[str, dict[str, float]] = {
        spec[0]: {} for spec in BACKEND_CELLS}
    warm_keys = {spec[0]: spec[1] for spec in BACKEND_CELLS}
    for cell_id, entry in cells.items():
        if not isinstance(entry, dict):
            continue
        for backend, warm_key in warm_keys.items():
            ratio = _finite_positive(entry.get(warm_key))
            if ratio is not None:
                warm_maps[backend][cell_id] = ratio
    for spec in BACKEND_CELLS:
        backend, warm_key = spec[0], spec[1]
        cold_key = spec[4]
        warm = warm_maps[backend]
        geo = _geomean(sorted(warm.values()))
        if geo is None:
            continue
        n = len(warm)
        for cell_id in sorted(cells):
            entry = cells[cell_id]
            if not isinstance(entry, dict):
                continue
            warm_ratio = _finite_positive(entry.get(warm_key))
            cold_ratio = _finite_positive(entry.get(cold_key))
            mode: str | None = None
            ratio: float | None = None
            if warm_ratio is not None and warm_ratio > A3_WARM_LAGGARD:
                mode, ratio = "warm", warm_ratio
            elif cold_ratio is not None and cold_ratio > A3_COLD_LAGGARD:
                mode, ratio = "cold", cold_ratio
            if mode is None or ratio is None:
                continue
            leverage: dict[str, float] = {}
            if mode == "warm":
                for target in A3_LEVERAGE_TARGETS:
                    leverage[f"geomean_at_{target:.1f}x"] = (
                        geo * (target / ratio) ** (1.0 / n)
                    )
            findings.append({
                "detector": "A3",
                "severity": "WARNING",
                "cell": cell_id,
                "backend": backend,
                "mode": mode,
                "ratio": ratio,
                "backend_warm_geomean": geo,
                "backend_warm_cells": n,
                "leverage": leverage,
                "message": (
                    f"{cell_id} {backend} {mode} laggard {ratio:.2f}x "
                    f"(backend warm geomean {geo:.2f}x over {n} cells"
                    + (
                        f"; -> {leverage['geomean_at_2.0x']:.2f}x at 2.0x, "
                        f"{leverage['geomean_at_1.0x']:.2f}x at 1.0x"
                        if leverage else ""
                    )
                    + ")"
                ),
            })
    return findings


def detect_a4_jvm_divergence(snapshot: dict) -> list[dict]:
    """A4 — cross-JVM divergence (GraalVM / Temurin on the same cell)."""
    findings: list[dict] = []
    cells = snapshot.get("cells", {}) or {}
    for cell_id in sorted(cells):
        entry = cells[cell_id]
        if not isinstance(entry, dict):
            continue
        temurin = _finite_positive(entry.get("warm_ratio"))
        graal = _finite_positive(entry.get("graalvm_warm_ratio"))
        if temurin is None or graal is None:
            continue
        divergence = graal / temurin
        if divergence > A4_DIVERGE_HI or divergence < A4_DIVERGE_LO:
            severity = (
                "WARNING"
                if (divergence >= A4_WARN_HI or divergence <= A4_WARN_LO)
                else "INFO"
            )
            findings.append({
                "detector": "A4",
                "severity": severity,
                "cell": cell_id,
                "temurin_warm_ratio": temurin,
                "graalvm_warm_ratio": graal,
                "divergence": divergence,
                "message": (
                    f"{cell_id} GraalVM {graal:.2f}x vs Temurin "
                    f"{temurin:.2f}x (divergence {divergence:.2f}x)"
                ),
            })
    return findings


def detect_a5_wave_jumps(
    latest: dict, previous: dict | None
) -> list[dict]:
    """A5 — snapshot-over-snapshot cell jumps vs the previous snapshot."""
    findings: list[dict] = []
    if previous is None:
        return findings
    latest_cells = latest.get("cells", {}) or {}
    prev_cells = previous.get("cells", {}) or {}
    for cell_id in sorted(set(latest_cells) & set(prev_cells)):
        new_entry = latest_cells[cell_id]
        old_entry = prev_cells[cell_id]
        if not isinstance(new_entry, dict) or not isinstance(old_entry, dict):
            continue
        for spec in BACKEND_CELLS:
            backend = spec[0]
            pairs = (("warm", spec[1]), ("cold", spec[4]))
            if backend != "temurin":
                pairs = (("warm", spec[1]),)
            for mode, key in pairs:
                new_ratio = _finite_positive(new_entry.get(key))
                old_ratio = _finite_positive(old_entry.get(key))
                if new_ratio is None or old_ratio is None:
                    continue
                pct = (new_ratio - old_ratio) / old_ratio * 100.0
                if pct >= A5_REGRESS_PCT:
                    findings.append({
                        "detector": "A5",
                        "severity": "WARNING",
                        "cell": cell_id,
                        "backend": backend,
                        "mode": mode,
                        "old_ratio": old_ratio,
                        "new_ratio": new_ratio,
                        "pct_change": pct,
                        "message": (
                            f"{cell_id} {backend} {mode} regressed "
                            f"{old_ratio:.2f}x -> {new_ratio:.2f}x "
                            f"({pct:+.1f}%) vs "
                            f"{previous.get('id')}"
                        ),
                    })
                elif pct <= A5_DROP_PCT:
                    findings.append({
                        "detector": "A5",
                        "severity": "INFO",
                        "cell": cell_id,
                        "backend": backend,
                        "mode": mode,
                        "old_ratio": old_ratio,
                        "new_ratio": new_ratio,
                        "pct_change": pct,
                        "message": (
                            f"{cell_id} {backend} {mode} dropped "
                            f"{old_ratio:.2f}x -> {new_ratio:.2f}x "
                            f"({pct:+.1f}%) vs {previous.get('id')}: "
                            "confirm a real improvement, not an "
                            "accidental simplification"
                        ),
                    })
    return findings


def _slot_geomean(summary: object) -> float | None:
    if not isinstance(summary, dict):
        return None
    return _finite_positive(summary.get("geomean_ratio"))


def detect_a6_coverage(snapshots: list[dict]) -> list[dict]:
    """A6 — missing suite / speed-tier / cell coverage slots."""
    findings: list[dict] = []
    if not snapshots:
        return findings
    latest = snapshots[-1]
    latest_cells = latest.get("cells", {}) or {}
    # Canonical cells: the cell-id union over recent longitudinal
    # snapshots (last five), so ancient renamed cells age out instead of
    # flagging forever.
    canonical: set[str] = set()
    for snap in snapshots[-5:]:
        cells = snap.get("cells", {}) or {}
        if isinstance(cells, dict):
            canonical.update(
                cid for cid, e in cells.items() if isinstance(e, dict))
    # A backend is expected when it was ingested on any snapshot; a
    # backend that vanishes entirely from the latest snapshot is a
    # coverage loss, not a never-run backend.
    seen: set[str] = set()
    for snap in snapshots:
        cells = snap.get("cells", {}) or {}
        if not isinstance(cells, dict):
            continue
        for entry in cells.values():
            if not isinstance(entry, dict):
                continue
            for spec in BACKEND_CELLS:
                if _finite_positive(entry.get(spec[1])) is not None:
                    seen.add(spec[0])
    for spec in BACKEND_CELLS:
        backend, warm_key = spec[0], spec[1]
        if backend not in seen:
            continue
        missing = sorted(
            cid for cid in canonical
            if _finite_positive(
                latest_cells.get(cid, {}).get(warm_key)
                if isinstance(latest_cells.get(cid), dict) else None
            ) is None
        )
        for cell_id in missing:
            findings.append({
                "detector": "A6",
                "severity": "WARNING",
                "cell": cell_id,
                "backend": backend,
                "message": (
                    f"{cell_id} has no {backend} warm ratio on latest "
                    f"snapshot {latest.get('id')}"
                ),
            })
    # Single reverse pass for every NoFib slot's last-seen value (was
    # one reverse scan per slot).
    last_seen_by_slot: dict[str, dict] = {}
    for snap in reversed(snapshots[:-1]):
        for slot in NOFIB_SLOTS:
            if slot in last_seen_by_slot:
                continue
            value = _slot_geomean(snap.get(slot))
            if value is not None:
                last_seen_by_slot[slot] = {
                    "id": snap.get("id"), "geomean_ratio": value}
    for slot in NOFIB_SLOTS:
        if _slot_geomean(latest.get(slot)) is not None:
            continue
        last_seen = last_seen_by_slot.get(slot)
        if last_seen is None:
            findings.append({
                "detector": "A6",
                "severity": "INFO",
                "slot": slot,
                "message": (
                    f"{slot} is null on latest snapshot "
                    f"{latest.get('id')} and was never populated"
                ),
            })
        else:
            findings.append({
                "detector": "A6",
                "severity": "WARNING",
                "slot": slot,
                "last_snapshot_id": last_seen["id"],
                "last_geomean_ratio": last_seen["geomean_ratio"],
                "message": (
                    f"{slot} is null on latest snapshot "
                    f"{latest.get('id')}; last: "
                    f"{last_seen['geomean_ratio']:.3f}x @ "
                    f"{last_seen['id']}"
                ),
            })
    return findings


def run_audit(
    history: dict,
    receipt: dict | None,
    head: str | None,
    cadence: int = CADENCE_COMMITS_DEFAULT,
    now: str | None = None,
    flag_registry: dict | None = None,
) -> dict:
    """Run all detectors; returns the receipt payload (deterministic)."""
    snapshots = history.get("snapshots", []) or []
    latest = snapshots[-1] if snapshots else {}
    previous = snapshots[-2] if len(snapshots) >= 2 else None
    findings: list[dict] = []
    findings.extend(detect_a1_tiny_ratios(latest))
    findings.extend(detect_a2_native_drift(latest))
    findings.extend(detect_a3_laggards(latest))
    findings.extend(detect_a4_jvm_divergence(latest))
    findings.extend(detect_a5_wave_jumps(latest, previous))
    findings.extend(detect_a6_coverage(snapshots))
    findings.extend(detect_inv_test_004_history(history))
    findings.extend(detect_stale_ab_experiments(history))
    findings.extend(detect_flag_sprawl_retirements(flag_registry))
    order = {"CRITICAL": 0, "WARNING": 1, "INFO": 2}
    findings.sort(key=lambda f: (
        order.get(f.get("severity", "INFO"), 3),
        f.get("detector", ""),
        f.get("cell", "") or f.get("slot", ""),
        f.get("backend", ""),
        f.get("mode", ""),
    ))
    by_detector: dict[str, int] = {}
    by_severity: dict[str, int] = {}
    for finding in findings:
        by_detector[finding["detector"]] = (
            by_detector.get(finding["detector"], 0) + 1)
        by_severity[finding["severity"]] = (
            by_severity.get(finding["severity"], 0) + 1)
    return {
        "tool": "scripts/audit_perf_dashboard.py",
        "audited_at_utc": now or datetime.datetime.now(
            datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "audited_head_commit": head,
        "snapshot_count": len(snapshots),
        "latest_snapshot_id": latest.get("id"),
        "previous_snapshot_id": (
            previous.get("id") if previous is not None else None),
        "cadence": compute_cadence(history, receipt, head, cadence),
        "thresholds": {
            "cadence_commits": cadence,
            "a1_tiny_ratio": A1_TINY_RATIO,
            "a2_drift_hi": A2_DRIFT_HI,
            "a2_drift_lo": A2_DRIFT_LO,
            "a3_warm_laggard": A3_WARM_LAGGARD,
            "a3_cold_laggard": A3_COLD_LAGGARD,
            "a4_diverge_hi": A4_DIVERGE_HI,
            "a4_diverge_lo": A4_DIVERGE_LO,
            "a5_regress_pct": A5_REGRESS_PCT,
            "a5_drop_pct": A5_DROP_PCT,
        },
        "anomaly_counts": {
            "total": len(findings),
            "by_detector": by_detector,
            "by_severity": by_severity,
        },
        "findings": findings,
    }


def _fmt_ratio(value: object) -> str:
    ratio = _finite_positive(value)
    if ratio is None:
        return "n/a"
    return f"{ratio:.3f}x"


def render_markdown_report(audit: dict, history: dict) -> str:
    """Render the Markdown audit report (deterministic key order)."""
    cadence = audit.get("cadence", {})
    counts = audit.get("anomaly_counts", {})
    by_detector = counts.get("by_detector", {})
    by_severity = counts.get("by_severity", {})
    lines = [
        "# Performance Dashboard Audit (every 100 commits)",
        "",
        "_Periodic anomaly & parity pass over "
        "`docs/reports/perf-history.json`: flags anything that sticks out "
        "or is off. Advisory: counts never fail ingestion; `--enforce-cadence` "
        "and `--fail-on-critical` opt into hard gates._",
        "",
        f"Audited at {audit.get('audited_at_utc')} "
        f"(HEAD `{audit.get('audited_head_commit')}`). "
        f"Snapshots: `{audit.get('snapshot_count')}` "
        f"(latest `{audit.get('latest_snapshot_id')}`).",
        "",
        "## Cadence",
        "",
        "| Probe | Commits | Status |",
        "| --- | --- | --- |",
        f"| Since snapshot `{cadence.get('latest_snapshot_id')}` "
        f"(`{cadence.get('latest_snapshot_commit')}`) "
        f"| {cadence.get('commits_since_snapshot')} "
        f"| `{cadence.get('snapshot_status')}` |",
        f"| Since last audit (`{cadence.get('audited_head_commit')}`) "
        f"| {cadence.get('commits_since_audit')} "
        f"| `{cadence.get('audit_status')}` |",
        "",
        f"Cadence gate: `{cadence.get('cadence_commits')}` commits "
        "(`FRESH` = `< 100` commits since last audit/snapshot, "
        "`DUE` = `>= 100`). "
        "`--enforce-cadence` exits non-zero when the audit is `DUE`.",
        "",
        "## Anomaly counts",
        "",
        "| Detector | Findings |",
        "| --- | --- |",
    ]
    for detector in ("A1", "A2", "A3", "A4", "A5", "A6", "A7", "A8", "A9"):
        lines.append(f"| `{detector}` | {by_detector.get(detector, 0)} |")
    lines += [
        f"| Total | {counts.get('total', 0)} |",
        "",
        "| Severity | Findings |",
        "| --- | --- |",
    ]
    for severity in ("CRITICAL", "WARNING", "INFO"):
        lines.append(f"| `{severity}` | {by_severity.get(severity, 0)} |")
    lines += ["", "## Findings", ""]
    findings = audit.get("findings", [])
    if not findings:
        lines.append("_No anomalies: every detector is clean._")
    else:
        current: str | None = None
        for finding in findings:
            detector = finding.get("detector", "?")
            if detector != current:
                current = detector
                lines += ["", f"### {detector}", ""]
            lines.append(
                f"- [`{finding.get('severity')}`] {finding.get('message')}")
    lines += [
        "",
        "## Method",
        "",
        "- `A1` flags any warm/cold ratio `< 0.05x` on any backend "
        "(handicapped-oracle / DCE suspect).",
        "- `A2` compares each backend's paired `*_warm_native_ms` / "
        "`*_cold_native_ms` against Temurin's canonical `native_warm_ms` / "
        "`native_cold_ms` on the same cell (`> 4.0x` / `< 0.25x`; "
        "`CRITICAL` at `>= 10x` / `<= 0.1x`).",
        "- `A3` lists warm `> 10x` / cold `> 25x` laggards per backend "
        "with exact geomean leverage at `2.0x` / `1.0x`.",
        "- `A4` flags GraalVM / Temurin warm divergence `> 1.75x` / "
        "`< 0.55x` (`WARNING` at `>= 2.0x` / `<= 0.5x`, else `INFO`).",
        "- `A5` flags wave-over-wave jumps vs the previous snapshot "
        "(`>= +25%` regression `WARNING`; `<= -50%` drop `INFO`).",
        "- `A6` flags missing warm ratios on active backends and NoFib "
        "speed slots that are `null` on the latest snapshot but populated "
        "on an earlier one (with the last-seen value).",
        "- `A7` flags unprovenanced non-JVM head-to-head data "
        "(`INV-TEST-004` `CRITICAL`): live CLR/R2R/NativeAOT/LLVM/WasmGC "
        "cells, backend summaries, or NoFib scaling rows across EVERY "
        "snapshot — and every rendered head-to-head line in "
        "`PERF-DASHBOARD.md` — without canonical-hs-pipeline `accept` "
        "provenance. Quarantined (`synthetic_kernel_archive`) or "
        "canonically provenanced data is clean.",
        "- `A8` flags `ab_experiments[]` entries whose watched "
        "CompilerEpoch components advanced past their recorded "
        "`compiler_epoch` (`stale-needs-reeval`, `WARNING`; re-run via "
        "`scripts/run_ab_reeval.py`), plus entries with malformed "
        "additive epoch metadata (hard refusal lives in "
        "`perf_dashboard` load/ingest).",
        "- `A9` flags any phase-2 `retire-dead` / "
        "`retire-commit-default` flag-sprawl registry row (regardless "
        "of production reads, `CRITICAL`), a registry total `>= 165`, "
        "keep-sets off their pinned exact counts, resurrected "
        "retired toggles, unknown buckets/kinds, duplicate rows, "
        "rationale-less, negative/non-integer-count, padded-name, "
        "or empty-default rows, non-integer or drifted summary "
        "counts (including extra keys), and malformed registries "
        "(fail closed).",
        "",
    ]
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Periodic (every 100 commits) perf dashboard "
                    "anomaly & parity auditor.")
    parser.add_argument(
        "--history", default=str(DEFAULT_HISTORY),
        help="perf-history.json ledger to audit")
    parser.add_argument(
        "--audit-json", default=str(DEFAULT_AUDIT_JSON),
        help="JSON receipt output path (used with --write-report)")
    parser.add_argument(
        "--report-md", default=str(DEFAULT_REPORT_MD),
        help="Markdown report output path (used with --write-report)")
    parser.add_argument(
        "--cadence-commits", type=int, default=CADENCE_COMMITS_DEFAULT,
        help="commits between audits before the cadence reads DUE")
    parser.add_argument(
        "--check", action="store_true",
        help="validate ledger schema/integrity and report anomaly counts "
             "(advisory: exits 0 unless --fail-on-critical fires)")
    parser.add_argument(
        "--write-report", "--write", dest="write_report",
        action="store_true",
        help="write the JSON receipt and Markdown report")
    parser.add_argument(
        "--dashboard-md", default=str(DEFAULT_DASHBOARD_MD),
        help="rendered PERF-DASHBOARD.md to scan for leaked "
             "non-JVM ratios (detector A7)")
    parser.add_argument(
        "--fail-on-critical", action="store_true",
        help="exit 1 when any CRITICAL finding is present")
    parser.add_argument(
        "--enforce-cadence", action="store_true",
        help="exit 2 when commits since last audit >= --cadence-commits")
    return parser


def _attach_markdown_findings(audit: dict, md_findings: list[dict]) -> dict:
    """Merge rendered-dashboard A7 findings into an audit receipt."""
    if not md_findings:
        return audit
    findings = list(audit.get("findings", [])) + list(md_findings)
    order = {"CRITICAL": 0, "WARNING": 1, "INFO": 2}
    findings.sort(key=lambda f: (
        order.get(f.get("severity", "INFO"), 3),
        f.get("detector", ""),
        f.get("cell", "") or f.get("slot", ""),
        f.get("backend", ""),
        f.get("mode", ""),
    ))
    by_detector: dict[str, int] = {}
    by_severity: dict[str, int] = {}
    for finding in findings:
        by_detector[finding["detector"]] = (
            by_detector.get(finding["detector"], 0) + 1)
        by_severity[finding["severity"]] = (
            by_severity.get(finding["severity"], 0) + 1)
    audit["findings"] = findings
    audit["anomaly_counts"] = {
        "total": len(findings),
        "by_detector": by_detector,
        "by_severity": by_severity,
    }
    return audit


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    history_path = Path(args.history)
    history, errors = load_history(history_path)
    if errors:
        for error in errors:
            print(f"audit_perf_dashboard: error: {error}", file=sys.stderr)
        return 1
    receipt = load_receipt(Path(args.audit_json))
    head = _git_head()
    try:
        flag_registry = json.loads(
            DEFAULT_FLAG_REGISTRY.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        flag_registry = {"flags": "unreadable"}
    audit = run_audit(
        history, receipt, head, cadence=args.cadence_commits,
        flag_registry=flag_registry)
    try:
        md_text = Path(args.dashboard_md).read_text(encoding="utf-8")
    except (OSError, ValueError):
        md_text = ""
    if md_text:
        audit = _attach_markdown_findings(
            audit, detect_inv_test_004_markdown(md_text, history))
    if args.write_report:
        audit_path = Path(args.audit_json)
        audit_path.parent.mkdir(parents=True, exist_ok=True)
        audit_path.write_text(
            json.dumps(audit, indent=2, sort_keys=True) + "\n",
            encoding="utf-8")
        report_path = Path(args.report_md)
        report_path.parent.mkdir(parents=True, exist_ok=True)
        report_path.write_text(
            render_markdown_report(audit, history), encoding="utf-8")
        print(f"audit_perf_dashboard: wrote {audit_path}")
        print(f"audit_perf_dashboard: wrote {report_path}")
    counts = audit["anomaly_counts"]
    cadence = audit["cadence"]
    print(
        f"audit_perf_dashboard: snapshots={audit['snapshot_count']} "
        f"latest={audit['latest_snapshot_id']} "
        f"total={counts['total']} "
        f"critical={counts['by_severity'].get('CRITICAL', 0)} "
        f"warning={counts['by_severity'].get('WARNING', 0)} "
        f"info={counts['by_severity'].get('INFO', 0)} "
        f"since_snapshot={cadence['commits_since_snapshot']} "
        f"({cadence['snapshot_status']}) "
        f"since_audit={cadence['commits_since_audit']} "
        f"({cadence['audit_status']})")
    if args.fail_on_critical and counts["by_severity"].get("CRITICAL", 0):
        return 1
    if args.enforce_cadence and cadence["audit_status"] == "DUE":
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
