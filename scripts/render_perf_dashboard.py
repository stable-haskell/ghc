#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Platform-stratified perf comparison history and dashboard section.

``x86_64-linux`` (Hetzner i9-9900K, P2 idle-filler) and ``aarch64-darwin``
runners measure on different silicon, so their numbers MUST never mix in
trendlines, deltas, or headline summaries. This script reads the
``perf-history.json`` ledger (via ``perf_dashboard.load_history``,
read-only), groups snapshots by canonical platform
(``ingest_wave_results.normalize_platform``: explicit ``snapshot["platform"]``
when present, else inferred from ``snapshot["host"]``, else ``"unknown"``),
and renders:

- a **Platform Stratification** summary table (Markdown) injected into
  ``docs/reports/PERF-DASHBOARD.md`` between
  ``PLATFORM-STRATIFICATION`` markers (idempotent; other content untouched);
- a matching ``<section id="platform-stratification">`` with a platform
  selector injected into ``docs/reports/perf-dashboard.html``;
- a ``perf-dashboard.json`` payload exporting ``"platforms"`` keyed by
  canonical platform (snapshot count, latest snapshot id/host/geomean,
  same-platform delta).

Per-platform latest snapshot, trendline, and latest-vs-previous delta are
computed strictly within one platform: an ``x86_64-linux`` snapshot never
diffs against, and never overwrites, the ``aarch64-darwin`` latest. With
only ``aarch64-darwin`` snapshots present the output degrades to a single
platform row, preserving the existing dashboard meaning.

Malformed snapshots (non-object entries, garbage ``platform``/``host``
values) fall back to ``"unknown"`` and never crash rendering.

INV-TEST-004 mechanical refusal (see Note [INV-TEST-004 renderer gate]):
every rendered snapshot is classified ``verified`` (canonical
``accept`` provenance), ``legacy`` (JVM-only, no claim, no markers:
the historical path), ``quarantined`` (live hand-emitted kernel
markers: excluded from the canonical matrix and labeled, never
rendered head-to-head), or ``refused`` (live non-JVM data without
canonical ``accept`` provenance, a missing/mismatched canonical
``.hs`` SHA-256, an unverified canary digest, an explicit
``commit=unknown`` stamp, a divergent per-benchmark pair SHA or
adapted per-side source SHA, or a canonical-pair snapshot with
0 paired JVM cells). Any ``refused``
snapshot fails the run closed (exit 2, no output files written).
The canonical compiler-variant matrix covers exactly the eight
``COMPILER-VARIANTS.md`` variants in registry order, with honest
``gap`` cells (never fabricated telemetry), and the ledger-freshness
advisory mirrors ``check_all_dashboards.py`` (warning over 24h,
fail-closed only under ``--strict-freshness``).
"""

from __future__ import annotations

import argparse
import json
import math
import os
import re
import sys
import time
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parent
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash
from ingest_wave_results import normalize_platform
import audit_perf_dashboard as perf_audit

try:
    from compiler_variants import VARIANT_ORDER as _REGISTRY_VARIANT_ORDER
except ImportError:  # hermetic unit use without the registry module
    _REGISTRY_VARIANT_ORDER = ()

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
DEFAULT_MD_OUT = ROOT / "docs" / "reports" / "PERF-DASHBOARD.md"
DEFAULT_HTML_OUT = ROOT / "docs" / "reports" / "perf-dashboard.html"
DEFAULT_JSON_OUT = ROOT / "docs" / "reports" / "perf-dashboard.json"

PAYLOAD_SCHEMA = "ghcjvm-perf-platform-payload-v2"

MD_START = "<!-- PLATFORM-STRATIFICATION:START -->"
MD_END = "<!-- PLATFORM-STRATIFICATION:END -->"

# Note [Platform stratification]: canonical platform derivation lives in
# ``ingest_wave_results.normalize_platform`` (single source of truth);
# this renderer only groups by it. Unknown/malformed entries land in
# ``"unknown"`` so rendering stays total over legacy ledgers.


def snapshot_platform(snap: object) -> str:
    """Canonical platform for one snapshot (never raises)."""
    if not isinstance(snap, dict):
        return "unknown"
    try:
        return normalize_platform(snap.get("platform"), snap.get("host"))
    except ValueError:
        # Hand-edited garbage in an explicit snapshot["platform"] must
        # not crash rendering; quarantine it visibly instead.
        return "unknown"


def stratify_snapshots(history: dict) -> dict[str, list[dict]]:
    """Group ledger snapshots by canonical platform (ledger order kept)."""
    groups: dict[str, list[dict]] = {}
    snapshots = history.get("snapshots", []) if isinstance(history, dict) else []
    if not isinstance(snapshots, list):
        return {}
    for snap in snapshots:
        if not isinstance(snap, dict):
            continue
        groups.setdefault(snapshot_platform(snap), []).append(snap)
    return dict(sorted(groups.items()))


_MODE_SHORT = {"cold": "cold", "cold-e2e": "cold", "warm": "warm",
               "warm-jit": "warm", "phase": "phase",
               "phase-split": "phase"}


def _cell_mode(cell: object) -> str | None:
    """Normalized execution mode (cold/warm/phase) of a ledger cell."""
    if not isinstance(cell, dict):
        return None
    raw = cell.get("execution_mode") or cell.get("mode")
    return _MODE_SHORT.get(raw) if isinstance(raw, str) else None


def _cold_geomean(snap: dict) -> float | None:
    """Claimed cold geomean; never falls back to warm/overall keys."""
    summary = snap.get("suite_summary")
    if not isinstance(summary, dict):
        return None
    value = summary.get("geomean_cold_ratio")
    if (not isinstance(value, bool) and isinstance(value, (int, float))
            and math.isfinite(value) and value > 0):
        return float(value)
    return None


def _warm_geomean(snap: dict) -> float | None:
    summary = snap.get("suite_summary")
    if not isinstance(summary, dict):
        return None
    # Linux9/Darwin pair snapshots mint ``geomean_ratio`` (wall-clock
    # geomean over the pair cells); fall back to it when no warm key
    # is stamped so those waves still trend. Dict-pair snapshots with
    # a distorted claim are refused by ``_snapshot_geomean_problem``
    # before any trendline renders.
    for key in ("geomean_warm_ratio", "geomean_ratio"):
        value = summary.get(key)
        if (not isinstance(value, bool)
                and isinstance(value, (int, float))
                and math.isfinite(value) and value > 0):
            return float(value)
    return None


def platform_trendline(snaps: list[dict]) -> list[dict]:
    """Per-point ``(id, timestamp, host, warm geomean)`` trendline."""
    return [
        {
            "id": snap.get("id"),
            "timestamp": snap.get("timestamp"),
            "host": snap.get("host"),
            "geomean_warm_ratio": _warm_geomean(snap),
            "geomean_cold_ratio": _cold_geomean(snap),
        }
        for snap in snaps
    ]


def platform_delta(snaps: list[dict]) -> dict | None:
    """Latest-vs-previous warm-geomean delta within ONE platform.

    Returns None when the platform has fewer than two snapshots or
    either geomean is unusable. Never diffs across platforms: callers
    pass a single platform's snapshot list.
    """
    if len(snaps) < 2:
        return None
    old, new = snaps[-2], snaps[-1]
    old_geo, new_geo = _warm_geomean(old), _warm_geomean(new)
    if old_geo is None or new_geo is None:
        return None
    return {
        "old_snapshot_id": old.get("id"),
        "new_snapshot_id": new.get("id"),
        "old_geomean_warm_ratio": old_geo,
        "new_geomean_warm_ratio": new_geo,
        "delta_pct": (new_geo - old_geo) / old_geo * 100.0,
        "log10_delta": math.log10(new_geo) - math.log10(old_geo),
    }


def platform_payload(history: dict,
                     history_path: object = None) -> dict:
    """Dashboard payload: per-platform counts, latest, and delta."""
    groups = stratify_snapshots(history)
    audit = audit_history_provenance(history)
    matrix = variant_matrix(history)
    platforms: dict[str, dict] = {}
    for plat, snaps in groups.items():
        latest = snaps[-1]
        latest_geo = _warm_geomean(latest)
        delta = platform_delta(snaps)
        platforms[plat] = {
            "snapshot_count": len(snaps),
            "latest_snapshot_id": latest.get("id"),
            "latest_host": latest.get("host"),
            "latest_timestamp": latest.get("timestamp"),
            "latest_geomean_warm_ratio": latest_geo,
            "latest_geomean_cold_ratio": _cold_geomean(latest),
            "previous_geomean_cold_ratio": (
                _cold_geomean(snaps[-2]) if len(snaps) >= 2 else None),
            "previous_geomean_warm_ratio": (
                delta["old_geomean_warm_ratio"] if delta else None),
            "delta_pct_vs_previous_same_platform": (
                delta["delta_pct"] if delta else None),
            "log10_delta_vs_previous_same_platform": (
                delta["log10_delta"] if delta else None),
            "trendline": platform_trendline(snaps),
        }
    payload: dict = {"schema": PAYLOAD_SCHEMA, "platforms": platforms}
    payload["provenance"] = {
        "counts": audit["counts"],
        "refused_snapshot_ids": audit["refused_ids"],
        "quarantined_snapshot_ids": audit["quarantined_ids"],
        "snapshots": audit["snapshots"],
    }
    payload["variant_matrix"] = matrix
    if history_path is not None:
        payload["freshness"] = history_freshness(history_path)
    return payload


# Note [INV-TEST-004 renderer gate]: this renderer is the second
# mechanical refusal point after ``ingest_wave_results.py`` (see also
# ``audit_perf_dashboard.detect_inv_test_004_provenance``, the A7
# oracle reused here so the gate cannot drift from the auditor).
# ``snapshot_provenance_verdict`` classifies one ledger snapshot as
# ``verified`` (live non-JVM data fully covered by a canonical
# ``accept`` provenance, i.e. same-source SHA-256 + identical argv +
# byte-identical stdout + passing 2-seed canary proven at ingest),
# ``legacy`` (JVM-only head-to-head data with no provenance claim and
# no hand-emitter markers: the historical path, rendered with a legacy
# badge, never promoted to a canonical claim), ``quarantined`` (live
# hand-emitted kernel markers: excluded from the canonical matrix and
# labeled, never rendered head-to-head), or ``refused`` (a live claim
# that fails verification: unprovenanced non-JVM data, a missing or
# non-SHA-256 canonical ``.hs`` digest, a one-sided/mismatched stdout
# digest, or a failing/absent-seed canary). ``main`` fails closed
# (exit 2, no output files) on any ``refused`` snapshot.

# The eight canonical compiler variants (``docs/architecture`` contract
# ``COMPILER-VARIANTS.md``; ``ghc-ng-wasmgc``/``ghc-ng-clr`` are out of
# scope for this matrix). Order follows ``compiler_variants``
# registry order; the literal fallback preserves that order when the
# registry module is unavailable.
_W258_MATRIX_SET = frozenset((
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
))
_W258_MATRIX_FALLBACK = (
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
)
_CANONICAL_MATRIX_VARIANTS: tuple[str, ...] = tuple(
    k for k in _REGISTRY_VARIANT_ORDER if k in _W258_MATRIX_SET)
if not _CANONICAL_MATRIX_VARIANTS:
    _CANONICAL_MATRIX_VARIANTS = _W258_MATRIX_FALLBACK
else:  # Registry drift guard: never silently drop a matrix variant.
    _CANONICAL_MATRIX_VARIANTS = _CANONICAL_MATRIX_VARIANTS + tuple(
        k for k in _W258_MATRIX_FALLBACK
        if k not in _CANONICAL_MATRIX_VARIANTS)
CANONICAL_MATRIX_VARIANTS: tuple[str, ...] = _CANONICAL_MATRIX_VARIANTS

FRESHNESS_STALE_AFTER_HOURS = 24.0

VERDICT_VERIFIED = "verified"
VERDICT_LEGACY = "legacy"
VERDICT_QUARANTINED = "quarantined"
VERDICT_REFUSED = "refused"

_SHA256_HEX_RE = re.compile(r"^[0-9a-f]{64}$")


def _finite_positive(value: object) -> float | None:
    """Finite positive float for *value*, else None (never raises)."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return float(value)


def _live_snapshot_view(snap: dict) -> dict:
    """Snapshot minus its quarantine archive (live-data scan only)."""
    return {k: v for k, v in snap.items()
            if k != "synthetic_kernel_archive"}


def _snapshot_claim_shape_problem(claim: object) -> str | None:
    """Strict shape check for a snapshot-level provenance claim.

    Returns a refusal reason, or None when the claim has canonical
    mode, all three evidence flags exactly True, and a present,
    well-formed ``canonical_source_sha256`` (per-benchmark dict of
    SHA-256 hex or a SHA-256 pin string). File-level hash
    verification happened at ingest; the renderer checks the claim
    is complete and well-formed (a missing digest is a refusal,
    never a silent legacy downgrade).
    """
    if not isinstance(claim, dict) or not claim:
        return ("INV-TEST-004: missing canonical_source_sha256: a "
                "provenance claim without canonical .hs digests is "
                "refused, never rendered head-to-head")
    if claim.get("provenance_mode") != dash.PROVENANCE_MODE_CANONICAL:
        return (
            "INV-TEST-004: refusing provenance_mode "
            f"{claim.get('provenance_mode')!r} (want "
            f"'{dash.PROVENANCE_MODE_CANONICAL}')")
    for flag in ("same_argv", "stdout_byte_identical",
                 "seeded_canary_passed"):
        if claim.get(flag) is not True:
            return (
                f"INV-TEST-004: refusing: {flag} is not True "
                "(identical argv, byte-identical stdout, and a "
                "passing 2-seed canary are required)")
    digest = claim.get("canonical_source_sha256")
    if isinstance(digest, str):
        if not _SHA256_HEX_RE.match(digest):
            return ("INV-TEST-004: missing canonical_source_sha256: "
                    "pin is not SHA-256 hex; refusing")
        return None
    if isinstance(digest, dict) and digest:
        bad = [k for k, v in digest.items()
               if not (isinstance(v, str)
                       and _SHA256_HEX_RE.match(v))]
        if bad:
            return ("INV-TEST-004: missing canonical_source_sha256: "
                    f"non-SHA-256 entries for {bad[:5]}; refusing")
        return None
    return ("INV-TEST-004: missing canonical_source_sha256: per-cell "
            ".hs hashes (dict) or a SHA-256 pin (string) required; "
            "refusing")


def _snapshot_digest_problem(snap: dict) -> str | None:
    """Refusal for one-sided/mismatched stdout digests (never raises).

    Any scope (snapshot top level, nested ``provenance``, or one cell)
    pinning a per-side stdout digest must pin BOTH sides with equal
    values: a one-sided or divergent digest is an unverified canary
    digest and the snapshot is refused. Scopes without digest keys
    carry no digest claim and are skipped (legacy path).
    """
    scopes: list[tuple[str, dict]] = [("<snapshot>", snap)]
    provenance = snap.get("provenance")
    if isinstance(provenance, dict):
        scopes.append(("<snapshot>.provenance", provenance))
    cells = snap.get("cells")
    if isinstance(cells, dict):
        for cell_id, entry in cells.items():
            if isinstance(entry, dict):
                scopes.append((f"cell {cell_id}", entry))
    for scope_name, scope in scopes:
        for native_key, target_key in dash.STDOUT_DIGEST_PAIRS:
            native = scope.get(native_key)
            target = scope.get(target_key)
            if native is None and target is None:
                continue
            if native is None or target is None:
                return (
                    f"INV-TEST-004: {scope_name} carries a one-sided "
                    f"stdout digest ({native_key}/{target_key}): "
                    "unverified canary digest; refusing")
            if str(native) != str(target):
                return (
                    f"INV-TEST-004: {scope_name} stdout digest "
                    f"mismatch ({native_key} != {target_key}): "
                    "unverified canary digest; refusing")
    return None


def _snapshot_canary_problem(snap: dict) -> str | None:
    """Refusal for failing/malformed seeded canaries (never raises).

    An explicit ``seeded_canary_passed is False`` anywhere is a
    refusal. A scope claiming ``True`` must name two distinct seeds;
    scopes without canary keys carry no canary claim (legacy path).
    """
    scopes: list[tuple[str, dict]] = [("<snapshot>", snap)]
    provenance = snap.get("provenance")
    if isinstance(provenance, dict):
        scopes.append(("<snapshot>.provenance", provenance))
    cells = snap.get("cells")
    if isinstance(cells, dict):
        for cell_id, entry in cells.items():
            if isinstance(entry, dict):
                scopes.append((f"cell {cell_id}", entry))
    for scope_name, scope in scopes:
        if "seeded_canary_passed" not in scope:
            continue
        if scope.get("seeded_canary_passed") is not True:
            return (
                f"INV-TEST-004: {scope_name} seeded_canary_passed "
                "is not True: the 2-seed anti-prebaking canary is "
                "required; refusing")
        seeds = scope.get("seeded_canary_seeds")
        if (not isinstance(seeds, list) or len(seeds) < 2
                or seeds[0] == seeds[1]):
            return (
                f"INV-TEST-004: {scope_name} claims a passing canary "
                "without two distinct seeded_canary_seeds; refusing")
    return None


# Note [Linux-9 canonical pair cells]: stratified Linux-9 snapshots
# carry per-cell pair provenance (``canonical_source_sha256`` plus
# native/target timings and ratio) keyed ``benchmark:tier:variant``
# (dict form) or as list cells with ``target=<variant>``, with NO
# snapshot-level provenance claim. ``_canonical_pair_cells`` scans
# both shapes total-order; a cell claiming a pairing (timings, ratio,
# or a source digest) for a matrix variant must prove it: well-formed
# SHA-256, divergent-SHA-free per benchmark+variant, and a ratio
# consistent with its timings. Unproven pair claims are refused here,
# never downgraded to ``legacy`` or rendered as an honest ``gap``.
_PAIR_RATIO_TOLERANCE = 1e-6


def _pair_cell_variant(cell_id: object, cell: dict) -> str | None:
    variant = cell.get("variant") or cell.get("target")
    if isinstance(variant, str) and variant:
        return variant
    if isinstance(cell_id, str) and ":" in cell_id:
        return cell_id.rsplit(":", 1)[-1]
    return None


def _canonical_pair_cells(snap: dict) -> list[tuple[str, dict]]:
    """(variant, cell) pairs claiming canonical pairing (never raises)."""
    out: list[tuple[str, dict]] = []
    cells = snap.get("cells")
    entries: list[tuple[object, object]] = []
    if isinstance(cells, dict):
        entries = list(cells.items())
    elif isinstance(cells, list):
        entries = [(entry.get("benchmark") if isinstance(entry, dict)
                    else None, entry) for entry in cells]
    for cell_id, entry in entries:
        if not isinstance(entry, dict):
            continue
        variant = _pair_cell_variant(cell_id, entry)
        if variant is None or variant not in CANONICAL_MATRIX_VARIANTS:
            continue
        is_claim = (
            "canonical_source_sha256" in entry
            or "ratio_target_over_native" in entry
            or ("native_ms" in entry and "target_ms" in entry))
        if is_claim:
            out.append((variant, entry))
    return out


def _snapshot_commit_problem(snap: dict) -> str | None:
    """Refusal for an explicit ``commit=unknown`` stamp (never raises).

    A snapshot stamped with a missing-value commit (``"unknown"`` /
    ``"unrecorded"`` / empty / non-string) pins no revision, so its
    head-to-head numbers can never render into PERF-DASHBOARD.md.
    Snapshots with no ``commit`` key at all keep the historical
    legacy/verified paths (pre-stamp ledgers); the ingestor now
    refuses to mint such snapshots.
    """
    if "commit" not in snap:
        return None
    commit = snap.get("commit")
    if (not isinstance(commit, str) or not commit.strip()
            or commit.strip().lower() in ("unknown", "unrecorded")):
        return (f"INV-TEST-004: snapshot commit {commit!r} does not "
                "pin a real git SHA (commit=unknown): refusing to "
                "render into PERF-DASHBOARD.md")
    return None


_JVM_PAIR_VARIANTS = frozenset(("temurin-jar", "graal-jar"))


def _host_platform_mismatch_problem(snap: dict) -> str | None:
    """Refusal when host positively identifies a different platform."""
    explicit = snap.get("platform")
    if not isinstance(explicit, str) or not explicit.strip():
        return None
    try:
        claimed = normalize_platform(explicit, None)
    except ValueError:
        return None  # malformed explicit platform: unknown-group path
    host_platform = normalize_platform(None, snap.get("host"))
    if host_platform != "unknown" and host_platform != claimed:
        return (f"INV-TEST-004: snapshot platform {claimed!r} contradicts "
                f"foreign host {snap.get('host')!r} ({host_platform!r}): "
                "foreign-host measurements must not enter this "
                "platform trendline; refusing")
    return None


def _canonical_pair_problem(snap: dict) -> str | None:
    """Refusal for unproven canonical-pair claims (never raises)."""
    pair_cells = _canonical_pair_cells(snap)
    # 0-JVM partial-overwrite gate applies to dict-form cells (the
    # linux9 ingestor's merged snapshot shape that becomes a
    # platform's latest row); list-form wave pair snapshots carry
    # their own ingest gate and may legitimately be single-variant.
    # Paired means ratio-bearing: a SHA-only JVM gap cell is no pair.
    # The gate protects the x86_64-linux top-line only: a Darwin
    # (aarch64-darwin) native ghc-ng wave trends on its own platform
    # row and cannot overwrite the Linux row, so it is exempt here
    # (per-cell SHA/canary/ratio checks below still apply).
    if (pair_cells and isinstance(snap.get("cells"), dict)
            and snapshot_platform(snap) != "aarch64-darwin"
            and not any(v in _JVM_PAIR_VARIANTS
                        and isinstance(c.get("ratio_target_over_native"),
                                       (int, float))
                        and not isinstance(
                            c.get("ratio_target_over_native"), bool)
                        for v, c in pair_cells)):
        return ("INV-TEST-004: canonical pair snapshot carries 0 paired "
                "JVM cells (temurin-jar/graal-jar): a partial "
                "native-only snapshot must not overwrite the "
                "dashboard; refusing")
    seen: dict[object, str] = {}
    for variant, cell in pair_cells:
        benchmark = cell.get("benchmark")
        digest = cell.get("canonical_source_sha256")
        if not (isinstance(digest, str) and _SHA256_HEX_RE.match(digest)):
            return (f"INV-TEST-004: canonical pair cell for {variant!r} "
                    "is missing a well-formed canonical_source_sha256: "
                    "unproven pair claim; refusing")
        mode = cell.get("provenance_mode")
        if mode is not None and mode != dash.PROVENANCE_MODE_CANONICAL:
            return (f"INV-TEST-004: canonical pair cell for {variant!r} "
                    f"provenance_mode {mode!r} is not "
                    f"{dash.PROVENANCE_MODE_CANONICAL!r}: adapted native "
                    "denominator; refusing")
        for side_key in ("native_source_sha256", "target_source_sha256"):
            side = cell.get(side_key)
            if side is not None and side != digest:
                return (f"INV-TEST-004: canonical pair cell for "
                        f"{variant!r} {side_key} diverges from "
                        "canonical_source_sha256: adapted native "
                        "denominator suspected; refusing")
        prior = seen.get(benchmark)
        if prior is not None and prior != digest:
            return (f"INV-TEST-004: canonical pair cells for "
                    f"{benchmark!r} carry divergent "
                    "canonical_source_sha256 digests across variants "
                    "(adapted/non-canonical denominator); refusing")
        seen[benchmark] = digest
        cell_platform = cell.get("platform")
        if isinstance(cell_platform, str) and cell_platform.strip():
            try:
                cell_canonical = normalize_platform(cell_platform, None)
            except ValueError:
                cell_canonical = None
            snap_platform = snapshot_platform(snap)
            if (cell_canonical is not None
                    and snap_platform != "unknown"
                    and cell_canonical != snap_platform):
                return (f"INV-TEST-004: canonical pair cell for "
                        f"{variant!r} platform {cell_canonical!r} "
                        f"contradicts snapshot platform "
                        f"{snap_platform!r}: foreign-host cell; refusing")
        ratio = cell.get("ratio_target_over_native")
        native_ms = cell.get("native_ms")
        target_ms = cell.get("target_ms")
        has = (ratio is not None, native_ms is not None,
               target_ms is not None)
        if any(has) and not all(has):
            return (f"INV-TEST-004: canonical pair cell for {variant!r} "
                    "carries a partial claim (ratio without both "
                    "timings, or timings without a ratio); refusing")
        if all(has):
            for name, value in (("native_ms", native_ms),
                                ("target_ms", target_ms),
                                ("ratio_target_over_native", ratio)):
                if _finite_positive(value) is None:
                    return (f"INV-TEST-004: canonical pair cell for "
                            f"{variant!r} carries a non-finite or "
                            f"non-positive {name}; refusing")
            expected = float(target_ms) / float(native_ms)  # type: ignore[arg-type]
            if abs(float(ratio) - expected) > _PAIR_RATIO_TOLERANCE * max(  # type: ignore[arg-type]
                    1.0, expected):
                return (f"INV-TEST-004: canonical pair cell for "
                        f"{variant!r} ratio_target_over_native disagrees "
                        "with target_ms/native_ms; refusing")
    return None


def _snapshot_geomean_problem(snap: dict) -> str | None:
    """Refusal when a claimed suite geomean distorts the trendline.

    Dict-form canonical-pair snapshots (linux9 merged shape): any
    claimed ``geomean_warm_ratio``/``geomean_ratio`` or ``paired_cells``
    count must recompute from the ratio-bearing pair cells. A claimed
    geomean over a partial/different cell set is refused, never
    rendered into the per-platform trendline.
    """
    if not isinstance(snap.get("cells"), dict):
        return None
    ratios = [_finite_positive(c.get("ratio_target_over_native"))
              for _v, c in _canonical_pair_cells(snap)]
    ratios = [r for r in ratios if r is not None]
    if not ratios:
        return None
    summary = snap.get("suite_summary")
    if not isinstance(summary, dict):
        return None
    paired = summary.get("paired_cells")
    if paired is not None and (isinstance(paired, bool)
                               or paired != len(ratios)):
        return ("INV-TEST-004: suite_summary.paired_cells "
                f"{paired!r} disagrees with {len(ratios)} ratio-bearing "
                "pair cell(s): partial snapshot; refusing")
    geomean = math.exp(sum(math.log(r) for r in ratios) / len(ratios))
    # Mode-tagged pair cells: cold/warm claims must recompute from
    # their own mode subset, never from the pooled geomean (a warm
    # value stamped as cold, or cold cells folded into warm, distorts
    # both trendlines). The pooled check below then only governs
    # ``geomean_ratio`` plus untagged-legacy warm keys.
    tagged: dict[str, list[float]] = {"cold": [], "warm": [], "phase": []}
    for _v, c in _canonical_pair_cells(snap):
        m = _cell_mode(c)
        r = _finite_positive(c.get("ratio_target_over_native"))
        if m is not None and r is not None:
            tagged[m].append(r)
    any_tagged = any(tagged.values())

    def _split_problem(key: str, vals: list[float]) -> str | None:
        if key not in summary or summary.get(key) is None:
            return None
        if not vals:
            return (f"INV-TEST-004: suite_summary.{key} claims a "
                    "mode with no tagged pair cells: unproven cold/warm "
                    "split; refusing")
        claimed = _finite_positive(summary.get(key))
        if claimed is None:
            return (f"INV-TEST-004: suite_summary.{key} "
                    f"{summary.get(key)!r} is not finite positive; "
                    "refusing")
        want = math.exp(sum(math.log(r) for r in vals) / len(vals))
        if abs(claimed - want) > 0.01 * max(1.0, want):
            return (f"INV-TEST-004: suite_summary.{key}={claimed} "
                    f"disagrees with {key} geomean {want} recomputed "
                    "from mode-tagged pair cells: conflated cold/warm "
                    "claim; refusing")
        return None

    problem = _split_problem("geomean_cold_ratio", tagged["cold"])
    if problem is not None:
        return problem
    if any_tagged:
        problem = _split_problem("geomean_warm_ratio", tagged["warm"])
        if problem is not None:
            return problem
    for key in ("geomean_warm_ratio", "geomean_ratio"):
        if key == "geomean_warm_ratio" and tagged["warm"]:
            continue  # validated against the warm subset above
        if key not in summary or summary.get(key) is None:
            continue
        claimed = _finite_positive(summary.get(key))
        if claimed is None:
            return (f"INV-TEST-004: suite_summary.{key} "
                    f"{summary.get(key)!r} is not finite positive; "
                    "refusing to render a distorted trendline")
        # 1% relative band absorbs ledger rounding of stored
        # aggregates while still refusing partial-set geomeans.
        if abs(claimed - geomean) > 0.01 * max(1.0, geomean):
            return ("INV-TEST-004: suite_summary."
                    f"{key}={claimed} disagrees with geomean "
                    f"{geomean} recomputed from pair cells: claimed "
                    "aggregate distorts the trendline; refusing")
    return None


def snapshot_provenance_verdict(snap: object) -> dict:
    """INV-TEST-004 verdict for one ledger snapshot (never raises)."""
    snap_id = snap.get("id") if isinstance(snap, dict) else None
    base = {"snapshot_id": snap_id, "markers": [],
            "live_backends": {}, "refused_backends": []}
    if not isinstance(snap, dict):
        return {**base,
                "verdict": VERDICT_LEGACY,
                "reason": "non-object entry carries no head-to-head data"}
    markers = perf_audit.snapshot_markers(_live_snapshot_view(snap))
    live = perf_audit.live_nonjvm_detail(snap)
    findings = perf_audit.detect_inv_test_004_provenance(snap)
    if markers:
        return {**base,
                "verdict": VERDICT_QUARANTINED,
                "reason": (
                    "INV-TEST-004: hand-emitted synthetic corpus "
                    f"markers {sorted(markers)} live outside "
                    "synthetic_kernel_archive: quarantined, never "
                    "rendered in the head-to-head table"),
                "markers": sorted(markers),
                "live_backends": live}
    if findings:
        refused = sorted({f.get("backend", "?") for f in findings})
        return {**base,
                "verdict": VERDICT_REFUSED,
                "reason": (
                    "INV-TEST-004: live non-JVM head-to-head data on "
                    f"{refused} with no canonical-hs-pipeline accept "
                    "provenance (missing canonical .hs SHA-256 / "
                    "unverified canary): refusing"),
                "live_backends": live,
                "refused_backends": refused}
    problem = _snapshot_commit_problem(snap)
    if problem is not None:
        return {**base, "verdict": VERDICT_REFUSED, "reason": problem,
                "live_backends": live}
    problem = _snapshot_digest_problem(snap)
    if problem is not None:
        return {**base, "verdict": VERDICT_REFUSED, "reason": problem,
                "live_backends": live}
    problem = _snapshot_canary_problem(snap)
    if problem is not None:
        return {**base, "verdict": VERDICT_REFUSED, "reason": problem,
                "live_backends": live}
    problem = _canonical_pair_problem(snap)
    if problem is not None:
        return {**base, "verdict": VERDICT_REFUSED, "reason": problem,
                "live_backends": live}
    problem = _host_platform_mismatch_problem(snap)
    if problem is not None:
        return {**base, "verdict": VERDICT_REFUSED, "reason": problem,
                "live_backends": live}
    problem = _snapshot_geomean_problem(snap)
    if problem is not None:
        return {**base, "verdict": VERDICT_REFUSED, "reason": problem,
                "live_backends": live}
    claim = dash.extract_ingest_provenance(snap)
    if claim is not None:
        problem = _snapshot_claim_shape_problem(claim)
        if problem is not None:
            return {**base, "verdict": VERDICT_REFUSED,
                    "reason": problem, "live_backends": live}
        return {**base, "verdict": VERDICT_VERIFIED,
                "reason": ("INV-TEST-004: snapshot-level "
                           "canonical-hs-pipeline provenance claim "
                           "verified (complete flags + SHA-256 digests)"),
                "live_backends": live}
    if live:
        return {**base, "verdict": VERDICT_VERIFIED,
                "reason": ("INV-TEST-004: live non-JVM backends "
                           f"{sorted(live)} each carry canonical "
                           "accept provenance"),
                "live_backends": live}
    pair_cells = _canonical_pair_cells(snap)
    if pair_cells:
        variants = sorted({variant for variant, _cell in pair_cells})
        return {**base, "verdict": VERDICT_VERIFIED,
                "reason": ("INV-TEST-004: per-cell canonical pair "
                           "provenance verified (SHA-256 digests + "
                           f"ratio/timing consistency) for {variants}"),
                "live_backends": live}
    return {**base, "verdict": VERDICT_LEGACY,
            "reason": ("JVM-only head-to-head data with no provenance "
                       "claim and no synthetic markers: historical "
                       "legacy path, never a canonical claim"),
            "live_backends": live}


def audit_history_provenance(history: object) -> dict:
    """Per-snapshot INV-TEST-004 audit over a ledger (never raises)."""
    snapshots = (history.get("snapshots", [])
                 if isinstance(history, dict) else [])
    if not isinstance(snapshots, list):
        snapshots = []
    verdicts = [snapshot_provenance_verdict(snap) for snap in snapshots]
    counts = {VERDICT_VERIFIED: 0, VERDICT_LEGACY: 0,
              VERDICT_QUARANTINED: 0, VERDICT_REFUSED: 0}
    for verdict in verdicts:
        counts[verdict["verdict"]] = (
            counts.get(verdict["verdict"], 0) + 1)
    return {
        "snapshots": verdicts,
        "counts": counts,
        "refused_ids": [v["snapshot_id"] for v in verdicts
                        if v["verdict"] == VERDICT_REFUSED],
        "quarantined_ids": [v["snapshot_id"] for v in verdicts
                            if v["verdict"] == VERDICT_QUARANTINED],
    }


def history_freshness(history_path: object,
                      *,
                      max_age_h: float = FRESHNESS_STALE_AFTER_HOURS,
                      now: float | None = None) -> dict:
    """Ledger freshness advisory for *history_path* (never raises).

    Mirrors ``check_all_dashboards.check_freshness``: older than
    *max_age_h* is stale (a warning; fail-closed only under
    ``--strict-freshness``).
    """
    if now is None:
        now = time.time()
    try:
        max_age = float(max_age_h)
    except (TypeError, ValueError):
        max_age = FRESHNESS_STALE_AFTER_HOURS
    try:
        mtime = os.stat(str(history_path)).st_mtime
    except (OSError, TypeError, ValueError):
        return {"path": str(history_path), "exists": False,
                "mtime_iso": None, "age_hours": None,
                "max_age_hours": max_age, "stale": False,
                "note": "history file missing: freshness not assessable"}
    age_h = (now - mtime) / 3600.0
    if age_h < 0:
        age_h = 0.0
    stale = age_h > max_age
    return {"path": str(history_path), "exists": True,
            "mtime_iso": time.strftime("%Y-%m-%dT%H:%M:%SZ",
                                       time.gmtime(mtime)),
            "age_hours": age_h, "max_age_hours": max_age,
            "stale": stale,
            "note": (f"perf-history.json is {age_h:.1f}h old "
                     f"(> {max_age:.0f}h)" if stale
                     else f"perf-history.json is {age_h:.1f}h old")}


def _snapshot_cells(snap: dict) -> dict:
    cells = snap.get("cells")
    return cells if isinstance(cells, dict) else {}


def _native_baseline_cells(snap: dict) -> int:
    """Cells carrying the shared native denominator timing."""
    count = 0
    for entry in _snapshot_cells(snap).values():
        if (isinstance(entry, dict)
                and _finite_positive(entry.get("native_warm_ms"))
                is not None):
            count += 1
    return count


def _graalvm_summary(snap: dict) -> dict | None:
    """GraalVM warm summary when it carries comparable data."""
    summary = snap.get("graalvm_warm")
    if not isinstance(summary, dict):
        return None
    if _finite_positive(summary.get("geomean_ratio")) is not None:
        return summary
    benchmarks = summary.get("benchmarks")
    if isinstance(benchmarks, dict) and benchmarks:
        return summary
    return None


def variant_evidence_for_snapshot(snap: dict) -> dict[str, dict[str, str]]:
    """Per-variant evidence for one snapshot (never raises).

    Only ledger-backed evidence counts: ``temurin-jar`` (the ledger's
    core Temurin JVM head-to-head) and ``graal-jar`` (GraalVM warm
    summary) report ``measured``; ``stock`` reports ``baseline``
    (the shared native denominator, not a variant sweep); every
    other canonical variant reports an honest ``gap`` (no dedicated
    ledger series: not measured, never fabricated).
    """
    evidence: dict[str, dict[str, str]] = {}
    if not isinstance(snap, dict):
        for variant in CANONICAL_MATRIX_VARIANTS:
            evidence[variant] = {"status": "gap",
                                 "detail": "no snapshot data"}
        return evidence
    summary = snap.get("suite_summary")
    paired = (summary.get("paired_cells")
              if isinstance(summary, dict) else None)
    geomean = _warm_geomean(snap)
    native_cells = _native_baseline_cells(snap)
    graal = _graalvm_summary(snap)
    pair_by_variant: dict[str, list[dict]] = {}
    for pair_variant, pair_cell in _canonical_pair_cells(snap):
        pair_by_variant.setdefault(pair_variant, []).append(pair_cell)
    for variant in CANONICAL_MATRIX_VARIANTS:
        pair_cells = pair_by_variant.get(variant, [])
        if pair_cells:
            ratios = [_finite_positive(c.get("ratio_target_over_native"))
                      for c in pair_cells]
            ratios = [r for r in ratios if r is not None]
            if variant == "stock":
                evidence[variant] = {
                    "status": "baseline",
                    "detail": (f"shared native denominator in "
                               f"{len(pair_cells)} canonical pair "
                               "cell(s) (SHA-256 verified)")}
            elif ratios:
                geo = math.exp(sum(math.log(r) for r in ratios)
                               / len(ratios))
                split = ""
                for m in ("cold", "warm", "phase"):
                    mv = [_finite_positive(c.get(
                        "ratio_target_over_native"))
                        for c in pair_cells if _cell_mode(c) == m]
                    mv = [v for v in mv if v is not None]
                    if mv:
                        mg = math.exp(sum(math.log(v) for v in mv)
                                      / len(mv))
                        split += f", {m}-geomean {mg:.3f}x"
                evidence[variant] = {
                    "status": "measured",
                    "detail": (f"{len(pair_cells)} canonical pair "
                               f"cell(s), SHA-256 verified, geomean "
                               f"{geo:.3f}x{split}")}
            else:
                evidence[variant] = {
                    "status": "measured",
                    "detail": (f"{len(pair_cells)} canonical pair "
                               "cell(s), SHA-256 verified")}
        elif variant == "temurin-jar":
            if (isinstance(paired, int) and paired > 0
                    and geomean is not None):
                evidence[variant] = {
                    "status": "measured",
                    "detail": (f"{paired} paired cells, warm geomean "
                               f"{geomean:.3f}x")}
            else:
                evidence[variant] = {
                    "status": "gap",
                    "detail": "no paired Temurin cells"}
        elif variant == "graal-jar":
            if graal is not None:
                evidence[variant] = {
                    "status": "measured",
                    "detail": "GraalVM warm summary present"}
            else:
                evidence[variant] = {
                    "status": "gap",
                    "detail": "no GraalVM summary"}
        elif variant == "stock":
            if native_cells:
                evidence[variant] = {
                    "status": "baseline",
                    "detail": (f"shared native denominator in "
                               f"{native_cells} cell(s)")}
            else:
                evidence[variant] = {
                    "status": "gap",
                    "detail": "no native denominator cells"}
        else:
            evidence[variant] = {
                "status": "gap",
                "detail": ("no dedicated ledger series "
                           "(not measured; never fabricated)")}
    return evidence


def variant_matrix(history: dict) -> dict[str, dict[str, dict[str, str]]]:
    """Canonical variant matrix for each platform's latest snapshot.

    Quarantined/refused snapshots never contribute measured cells:
    their whole row reports ``gap`` with the audit verdict as the
    detail, so unverified claims cannot leak into the matrix.
    """
    matrix: dict[str, dict[str, dict[str, str]]] = {}
    groups = (stratify_snapshots(history)
              if isinstance(history, dict) else {})
    audit = {v["snapshot_id"]: v
             for v in audit_history_provenance(history)["snapshots"]}
    for plat, snaps in groups.items():
        latest = snaps[-1] if snaps else None
        verdict = (audit.get(latest.get("id"), {}).get("verdict")
                   if isinstance(latest, dict) else None)
        if verdict in (VERDICT_QUARANTINED, VERDICT_REFUSED):
            matrix[plat] = {
                variant: {"status": "gap",
                          "detail": f"snapshot {verdict}; not rendered"}
                for variant in CANONICAL_MATRIX_VARIANTS}
        elif isinstance(latest, dict):
            matrix[plat] = variant_evidence_for_snapshot(latest)
        else:
            matrix[plat] = {
                variant: {"status": "gap",
                          "detail": "no snapshots on this platform"}
                for variant in CANONICAL_MATRIX_VARIANTS}
    return matrix


def _fmt_geomean(value: object) -> str:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value)):
        return "n/a"
    return f"{float(value):.3f}x"


def _fmt_delta(delta: dict | None) -> str:
    if delta is None:
        return "n/a (first snapshot on this platform)"
    pct = delta["delta_pct"]
    log = delta["log10_delta"]
    sign = "+" if pct >= 0 else ""
    return (f"{sign}{pct:.2f}% (log10 {log:+.3f}) "
            f"`{delta['old_snapshot_id']}` -> `{delta['new_snapshot_id']}`")


def _sanitize_cell_text(value: object) -> str:
    """Dashboard-cell text that can never trip the hygiene gate."""
    text = str(value).replace("None", "n/a").replace("NaN", "n/a")
    return text.replace("undefined", "n/a")


def _provenance_reason_short(reason: object, limit: int = 160) -> str:
    text = _sanitize_cell_text(reason)
    if len(text) > limit:
        text = text[:limit].rstrip() + " ..."
    return text


def render_provenance_markdown(history: dict) -> str:
    """INV-TEST-004 provenance verdicts (per-snapshot, fail-closed)."""
    audit = audit_history_provenance(history)
    counts = audit["counts"]
    lines = [
        "### Provenance (INV-TEST-004)",
        "",
        ("_Every snapshot is classified `verified` (canonical "
         "same-source `.hs` provenance), `legacy` (JVM-only historical "
         "data, never a canonical claim), `quarantined` (hand-emitted "
         "kernel markers: never head-to-head), or `refused` "
         "(unprovenanced live claim: the render fails closed)._"),
        "",
        (f"Verdicts: `{counts.get(VERDICT_VERIFIED, 0)}` verified, "
         f"`{counts.get(VERDICT_LEGACY, 0)}` legacy, "
         f"`{counts.get(VERDICT_QUARANTINED, 0)}` quarantined, "
         f"`{counts.get(VERDICT_REFUSED, 0)}` refused."),
        "",
        "| Snapshot | Platform | Verdict | Detail |",
        "| --- | --- | --- | --- |",
    ]
    if not audit["snapshots"]:
        lines.append("| _none_ | _none_ | _none_ | _no snapshots_ |")
    for verdict in audit["snapshots"]:
        snap_id = verdict["snapshot_id"]
        lines.append(
            f"| `{_sanitize_cell_text(snap_id)}` | "
            f"`{_sanitize_cell_text(snapshot_platform(_snapshot_by_id(history, snap_id)))}` | "
            f"`{verdict['verdict']}` | "
            f"{_provenance_reason_short(verdict['reason'])} |")
    lines.append("")
    return "\n".join(lines)


def _snapshot_by_id(history: dict, snap_id: object) -> dict:
    """Ledger snapshot with *snap_id*, or {} (never raises)."""
    try:
        snapshots = history.get("snapshots", [])
    except AttributeError:
        return {}
    if not isinstance(snapshots, list):
        return {}
    for snap in snapshots:
        if isinstance(snap, dict) and snap.get("id") == snap_id:
            return snap
    return {}


def _matrix_cell_short(cell: dict) -> str:
    status = cell.get("status")
    detail = _sanitize_cell_text(cell.get("detail"))
    if len(detail) > 64:
        detail = detail[:64].rstrip() + " ..."
    return f"{status} ({detail})"


def render_variant_matrix_markdown(history: dict) -> str:
    """Canonical compiler-variant matrix (latest per platform)."""
    matrix = variant_matrix(history)
    lines = [
        "### Compiler-Variant Matrix (canonical order)",
        "",
        ("_Latest snapshot per platform across the eight canonical "
         "variants. `measured`/`baseline` cells are ledger-backed; "
         "`gap` cells are honest non-measurements (never fabricated "
         "telemetry). Quarantined/refused snapshots contribute no "
         "measured cells._"),
        "",
        "| Platform | " + " | ".join(
            f"`{v}`" for v in CANONICAL_MATRIX_VARIANTS) + " |",
        "| --- | " + " | ".join("---"
                                for _ in CANONICAL_MATRIX_VARIANTS) + " |",
    ]
    if not matrix:
        lines.append("| _none_ | " + " | ".join(
            "_none_" for _ in CANONICAL_MATRIX_VARIANTS) + " |")
    for plat, row in matrix.items():
        cells = [_matrix_cell_short(row.get(v, {"status": "gap",
                                                "detail": "no data"}))
                 for v in CANONICAL_MATRIX_VARIANTS]
        lines.append(f"| `{plat}` | " + " | ".join(cells) + " |")
    lines.append("")
    return "\n".join(lines)


def render_freshness_markdown(history_path: object = None,
                              max_age_h: float = FRESHNESS_STALE_AFTER_HOURS
                              ) -> str:
    """Ledger freshness advisory (mirrors ``check_all_dashboards``)."""
    lines = [
        "### Ledger Freshness",
        "",
    ]
    if history_path is None:
        lines += ["_History path unknown: freshness not assessed._", ""]
        return "\n".join(lines)
    fresh = history_freshness(history_path, max_age_h=max_age_h)
    if not fresh["exists"]:
        lines += [f"_Freshness not assessable: {fresh['note']}._", ""]
        return "\n".join(lines)
    state = ("STALE" if fresh["stale"]
             else "fresh")
    lines += [
        (f"`perf-history.json`: `{fresh['mtime_iso']}`, "
         f"{fresh['age_hours']:.1f}h old "
         f"(threshold {fresh['max_age_hours']:.0f}h): **{state}**."),
        "",
    ]
    return "\n".join(lines)


def render_stratification_markdown(history: dict,
                                   history_path: object = None,
                                   max_age_h: float = (
                                       FRESHNESS_STALE_AFTER_HOURS)
                                   ) -> str:
    """Platform Stratification Markdown section (per-platform rows)."""
    groups = stratify_snapshots(history)
    lines = [
        "## Platform Stratification",
        "",
        "_Snapshots are grouped by canonical platform (`aarch64-darwin` vs "
        "`x86_64-linux`). Trendlines and deltas are computed strictly "
        "within one platform: an `x86_64-linux` snapshot never diffs "
        "against, and never overwrites, the `aarch64-darwin` latest._",
        "",
        "| Platform | Snapshots | Latest snapshot | Host | "
        "Warm geomean | Delta vs previous (same platform) |",
        "| --- | --- | --- | --- | --- | --- |",
    ]
    if not groups:
        lines.append("| _none_ | 0 | _none_ | _none_ | n/a | n/a |")
    for plat, snaps in groups.items():
        latest = snaps[-1]
        lines.append(
            f"| `{plat}` | {len(snaps)} | `{latest.get('id')}` | "
            f"{latest.get('host')} | {_fmt_geomean(_warm_geomean(latest))} | "
            f"{_fmt_delta(platform_delta(snaps))} |")
    lines += [
        "",
        "### Per-platform trendlines (warm geomean)",
        "",
    ]
    for plat, snaps in groups.items():
        points = [
            f"`{p['id']}`: {_fmt_geomean(p['geomean_warm_ratio'])}"
            for p in platform_trendline(snaps)
        ]
        lines.append(f"- `{plat}` ({len(snaps)}): " + (
            " -> ".join(points) if points else "_no snapshots_"))
    lines.append("")
    lines.append(render_provenance_markdown(history))
    lines.append(render_variant_matrix_markdown(history))
    lines.append(render_freshness_markdown(history_path,
                                           max_age_h=max_age_h))
    return "\n".join(lines)


def _html_escape(text: object) -> str:
    return (str(text).replace("&", "&amp;").replace("<", "&lt;")
            .replace(">", "&gt;").replace('"', "&quot;"))


def render_provenance_html(history: dict) -> str:
    """INV-TEST-004 provenance verdicts (static table, no scripts)."""
    audit = audit_history_provenance(history)
    counts = audit["counts"]
    rows = "\n".join(
        f"""      <tr><td><code>{_html_escape(v["snapshot_id"])}</code></td>
        <td><code>{_html_escape(snapshot_platform(_snapshot_by_id(history, v["snapshot_id"])))}</code></td>
        <td><code>{_html_escape(v["verdict"])}</code></td>
        <td>{_html_escape(_provenance_reason_short(v["reason"]))}</td></tr>"""
        for v in audit["snapshots"])
    if not rows:
        rows = ("      <tr><td>n/a</td><td>n/a</td><td>n/a</td>"
                "<td>no snapshots</td></tr>")
    return f"""<div class="provenance-gate">
  <h3>Provenance (INV-TEST-004)</h3>
  <p>Verdicts: <code>{counts.get(VERDICT_VERIFIED, 0)}</code> verified,
    <code>{counts.get(VERDICT_LEGACY, 0)}</code> legacy,
    <code>{counts.get(VERDICT_QUARANTINED, 0)}</code> quarantined,
    <code>{counts.get(VERDICT_REFUSED, 0)}</code> refused.
    Quarantined snapshots never render head-to-head; refused
    snapshots fail the render closed.</p>
  <table>
    <thead><tr><th>Snapshot</th><th>Platform</th><th>Verdict</th>
    <th>Detail</th></tr></thead>
    <tbody>
{rows}
    </tbody>
  </table>
</div>"""


def render_variant_matrix_html(history: dict) -> str:
    """Canonical compiler-variant matrix (static table, no scripts)."""
    matrix = variant_matrix(history)
    header = "\n".join(
        f"      <th><code>{_html_escape(v)}</code></th>"
        for v in CANONICAL_MATRIX_VARIANTS)
    rows = "\n".join(
        "      <tr><td><code>" + _html_escape(plat) + "</code></td>" + "".join(
            f"<td>{_html_escape(_matrix_cell_short(row.get(v, {'status': 'gap', 'detail': 'no data'})))}</td>"
            for v in CANONICAL_MATRIX_VARIANTS) + "</tr>"
        for plat, row in matrix.items())
    if not rows:
        rows = ("      <tr><td>n/a</td>" + "<td>n/a</td>" * len(
            CANONICAL_MATRIX_VARIANTS) + "</tr>")
    return f"""<div class="variant-matrix">
  <h3>Compiler-Variant Matrix (canonical order)</h3>
  <p>Latest snapshot per platform. <code>measured</code> and
    <code>baseline</code> cells are ledger-backed;
    <code>gap</code> cells are honest non-measurements.</p>
  <table>
    <thead><tr><th>Platform</th>
{header}
    </tr></thead>
    <tbody>
{rows}
    </tbody>
  </table>
</div>"""


def render_freshness_html(history_path: object = None,
                          max_age_h: float = FRESHNESS_STALE_AFTER_HOURS
                          ) -> str:
    """Ledger freshness advisory (static paragraph, no scripts)."""
    if history_path is None:
        return ('<div class="ledger-freshness"><h3>Ledger Freshness</h3>'
                '<p>History path unknown: freshness not assessed.</p></div>')
    fresh = history_freshness(history_path, max_age_h=max_age_h)
    if not fresh["exists"]:
        return (f'<div class="ledger-freshness"><h3>Ledger Freshness</h3>'
                f'<p>{_html_escape(fresh["note"])}.</p></div>')
    state = "STALE" if fresh["stale"] else "fresh"
    return (f'<div class="ledger-freshness"><h3>Ledger Freshness</h3>'
            f'<p><code>perf-history.json</code>: '
            f'<code>{_html_escape(fresh["mtime_iso"])}</code>, '
            f'{fresh["age_hours"]:.1f}h old '
            f'(threshold {fresh["max_age_hours"]:.0f}h): '
            f'<strong>{state}</strong>.</p></div>')


def render_stratification_html(history: dict,
                               history_path: object = None,
                               max_age_h: float = (
                                   FRESHNESS_STALE_AFTER_HOURS)
                               ) -> str:
    """Platform Stratification HTML section with a platform selector."""
    groups = stratify_snapshots(history)
    payload = platform_payload(history, history_path)
    options = "\n".join(
        f'      <option value="{_html_escape(plat)}">'
        f"{_html_escape(plat)} ({len(snaps)})</option>"
        for plat, snaps in groups.items())
    cards = "\n".join(
        f'''    <div class="platform-card" data-platform="{_html_escape(plat)}">
      <h3>{_html_escape(plat)} <span class="platform-count">
        {len(snaps)} snapshot(s)</span></h3>
      <p>Latest: <code>{_html_escape(snaps[-1].get("id"))}</code>
        host <code>{_html_escape(snaps[-1].get("host"))}</code>,
        warm geomean
        <strong>{_html_escape(_fmt_geomean(_warm_geomean(snaps[-1])))}</strong>.
        Delta vs previous (same platform):
        <code>{_html_escape(_fmt_delta(platform_delta(snaps)))}</code></p>
      <p class="platform-trend">Trendline:
        {" → ".join(
            _html_escape(f"{p['id']}: "
                         f"{_fmt_geomean(p['geomean_warm_ratio'])}")
            for p in platform_trendline(snaps)) if snaps else "none"}</p>
    </div>'''
        for plat, snaps in groups.items())
    provenance_section = render_provenance_html(history)
    matrix_section = render_variant_matrix_html(history)
    freshness_section = render_freshness_html(history_path,
                                              max_age_h=max_age_h)
    return f"""<section id="platform-stratification">
  <h2>Platform Stratification</h2>
  <p>Snapshots are grouped by canonical platform
    (<code>aarch64-darwin</code> vs <code>x86_64-linux</code>).
    Trendlines and deltas are computed strictly within one platform.</p>
  <label for="platform-selector">Platform:</label>
  <select id="platform-selector" onchange="filterPlatformCards(this.value)">
    <option value="all">all ({sum(len(s) for s in groups.values())})</option>
{options}
  </select>
{cards}
{provenance_section}
{matrix_section}
{freshness_section}
  <script>
  function filterPlatformCards(value) {{
    var cards = document.querySelectorAll('#platform-stratification .platform-card');
    cards.forEach(function (card) {{
      card.style.display = (value === 'all' || card.dataset.platform === value)
        ? '' : 'none';
    }});
  }}
  </script>
</section>
<!-- platform-payload: {json.dumps(payload["platforms"])} -->"""


def inject_marked_section(text: str, section: str,
                           start: str, end: str) -> str:
    """Insert/replace a marked section (idempotent; rest untouched)."""
    block = f"{start}\n{section.rstrip()}\n{end}"
    if start in text and end in text:
        pre, _, rest = text.partition(start)
        _, _, post = rest.partition(end)
        return f"{pre}{block}{post}"
    if not text.endswith("\n"):
        text += "\n"
    return f"{text}\n{block}\n"


def inject_html_section(html: str, section: str) -> str:
    """Inject the stratification section before </body> (idempotent)."""
    block = f"  {MD_START}\n{section}\n  {MD_END}"
    if MD_START in html and MD_END in html:
        pre, _, rest = html.partition(MD_START)
        _, _, post = rest.partition(MD_END)
        return f"{pre}{block}{post}"
    if "</body>" in html:
        return html.replace("</body>", f"{block}\n</body>", 1)
    if not html.endswith("\n"):
        html += "\n"
    return f"{html}\n{block}\n"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Stratify perf history by canonical platform and "
                    "render the Platform Stratification dashboard section.")
    ap.add_argument("--history", type=Path, default=DEFAULT_HISTORY)
    ap.add_argument("--md-out", type=Path, default=DEFAULT_MD_OUT,
                    help="PERF-DASHBOARD.md to inject the section into")
    ap.add_argument("--html-out", type=Path, default=DEFAULT_HTML_OUT,
                    help="perf-dashboard.html to inject the section into")
    ap.add_argument("--json-out", type=Path, default=DEFAULT_JSON_OUT,
                    help="perf-dashboard.json payload to write")
    ap.add_argument("--render", action="store_true",
                    help="inject the section into --md-out/--html-out and "
                         "write --json-out (default: print the Markdown "
                         "section to stdout, changing no files)")
    ap.add_argument("--max-age-h", type=float,
                    default=FRESHNESS_STALE_AFTER_HOURS,
                    help="ledger freshness threshold in hours "
                         "(default: 24.0)")
    ap.add_argument("--strict-freshness", action="store_true",
                    help="a stale ledger fails closed (exit 2) instead of "
                         "warning")
    args = ap.parse_args(argv)

    try:
        history = dash.load_history(args.history)
    except (OSError, ValueError) as exc:
        print(f"render_perf_dashboard: cannot load history: {exc}",
              file=sys.stderr)
        return 2

    audit = audit_history_provenance(history)
    for verdict in audit["snapshots"]:
        print(f"render_perf_dashboard: provenance "
              f"{verdict['snapshot_id']}: {verdict['verdict']}")
    fresh = history_freshness(args.history, max_age_h=args.max_age_h)
    if fresh["exists"]:
        print(f"render_perf_dashboard: freshness: {fresh['note']}")
        if fresh["stale"]:
            print(f"render_perf_dashboard: warning: freshness: "
                  f"{fresh['note']}", file=sys.stderr)
    if audit["refused_ids"]:
        print(f"render_perf_dashboard: INV-TEST-004 mechanical refusal: "
              f"snapshots {audit['refused_ids']} carry unprovenanced "
              f"live claims; refusing (no canonical head-to-head)",
              file=sys.stderr)
        if args.render:
            return 2
    if fresh["stale"] and args.strict_freshness:
        print("render_perf_dashboard: refusing stale ledger under "
              "--strict-freshness", file=sys.stderr)
        return 2

    payload = platform_payload(history, args.history)
    md_section = render_stratification_markdown(history, args.history,
                                                max_age_h=args.max_age_h)
    html_section = render_stratification_html(history, args.history,
                                              max_age_h=args.max_age_h)

    for plat, snaps in sorted(stratify_snapshots(history).items()):
        latest = snaps[-1]
        print(f"render_perf_dashboard: platform {plat}: {len(snaps)} "
              f"snapshot(s), latest {latest.get('id')} "
              f"({_fmt_geomean(_warm_geomean(latest))})")

    if not args.render:
        print(md_section)
        return 2 if audit["refused_ids"] else 0

    if args.md_out.exists():
        md_text = args.md_out.read_text(encoding="utf-8")
    else:
        md_text = "# Managed/Native Performance Dashboard (log10 scale)\n"
    args.md_out.parent.mkdir(parents=True, exist_ok=True)
    args.md_out.write_text(
        inject_marked_section(md_text, md_section, MD_START, MD_END),
        encoding="utf-8")

    if args.html_out.exists():
        html_text = args.html_out.read_text(encoding="utf-8")
    else:
        html_text = ("<!DOCTYPE html><html><body>\n</body></html>\n")
    args.html_out.parent.mkdir(parents=True, exist_ok=True)
    args.html_out.write_text(inject_html_section(html_text, html_section),
                             encoding="utf-8")

    args.json_out.parent.mkdir(parents=True, exist_ok=True)
    args.json_out.write_text(json.dumps(payload, indent=2) + "\n",
                             encoding="utf-8")
    print(f"render_perf_dashboard: wrote {args.md_out}, {args.html_out}, "
          f"{args.json_out}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
