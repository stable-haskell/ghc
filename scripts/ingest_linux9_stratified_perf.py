#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed ingestor for Linux9 stratified perf receipts (INV-TEST-004).

Reads one receipt written by ``scripts/run_linux9_stratified_perf.py``
(``ghcjvm-linux9-stratified-perf-receipt-v1``), re-verifies every cell
against the INV-TEST-004 same-source contract, and merges the verified
paired cells into the ``perf-history.json`` ledger (via
``perf_dashboard.load_history`` / ``upsert_snapshot`` /
``save_history``) as one ``linux9-stratified`` snapshot.

A cell ingests as ``ok`` only when it proves same-source provenance:
a present, well-formed ``canonical_source_sha256`` shared by the
native baseline and every target (``llvm``, ``clr``, ``wasmgc``,
``temurin-jar``, ``graal-jar``), a passing 2-seed canary
(``seeded_canary_passed is True``: byte-identical native/target
stdout on every seed, stdout differing across seeds so prebaked
constant output cannot pass), both timings recorded, and a ratio
consistent with those timings. Honest
``unsupported-canonical-gap`` cells merge as ``unsupported`` and
record no timings. Every other terminal status merges as
``compile_error`` and carries no ratio.

Refusal is fail-closed (exit 2, history untouched): wrong schema,
synthetic/hand-emitted kernel fingerprints anywhere in the receipt,
a non-``x86_64-linux`` platform, zero cells, a counts/cells
disagreement, an unknown variant/tier/status, a missing or
malformed provenance SHA, a failing canary on a ``paired`` claim, a
stdout-mismatch claim masquerading as paired, timings on a gap
cell, a ratio on a non-paired cell, or an inconsistent ratio.
Phase-2 hardening also refuses, before the ledger is touched: a
missing/``unknown``/``unrecorded`` commit (a snapshot stamped
``commit=unknown`` proves no revision), a non-canonical provenance
mode or per-side source SHA (adapted native denominators), divergent
``canonical_source_sha256`` digests for one benchmark across variants
or against the committed on-disk canonical ``.hs`` hashes, and —
on the top-line ``perf-history.json`` ledger, including under
``--dry-run`` — a receipt with zero paired JVM cells
(``temurin-jar``/``graal-jar``), whose partial native-only cells must
never overwrite the top-line history.

``--dry-run`` verifies without writing. ``--history`` names the
ledger to merge into (default ``docs/reports/perf-history.json``).
A receipt whose verified cells contain no paired measurements
ingests honestly (exit 0) but leaves the ledger untouched: an
honest all-gap outcome proves nothing to trend.
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import math
import re
import sys
from pathlib import Path

DRIVER_DIR = Path(__file__).resolve().parent
if str(DRIVER_DIR) not in sys.path:
    sys.path.insert(0, str(DRIVER_DIR))

import perf_dashboard as dash  # noqa: E402
from ingest_wave_results import normalize_platform  # noqa: E402
import run_canonical_multibackend as cmb  # noqa: E402
import run_linux9_stratified_perf as runner  # noqa: E402

RECEIPT_SCHEMA = runner.RECEIPT_SCHEMA
CANONICAL_PLATFORM = runner.CANONICAL_PLATFORM
HISTORY_DEFAULT = dash.DEFAULT_HISTORY

KNOWN_STATUSES = frozenset({
    cmb.STATUS_PAIRED,
    cmb.STATUS_GAP,
    cmb.STATUS_NATIVE_FAILED,
    cmb.STATUS_MISMATCH,
    cmb.STATUS_TARGET_EXEC_FAILED,
    cmb.STATUS_TIMEOUT,
})

_SHA256_HEX_RE = re.compile(r"\A[0-9a-f]{64}\Z")

_RATIO_TOLERANCE = 1e-6


def _cell_workload_tag(cell: dict) -> str | None:
    """Return benchmark sub-workload (e.g. ``--variant=opaque-pap``) if present."""
    for field in ("workload", "case"):
        val = cell.get(field)
        if isinstance(val, str) and val:
            return val
    argv = cell.get("argv")
    if isinstance(argv, list):
        for i, arg in enumerate(argv):
            if not isinstance(arg, str):
                continue
            if arg.startswith("--variant=") and len(arg) > len("--variant="):
                return arg.split("=", 1)[1]
            if arg == "--variant" and i + 1 < len(argv) and isinstance(argv[i + 1], str) and argv[i + 1]:
                return argv[i + 1]
    return None


def _refuse(reason: str) -> tuple[None, str]:
    return None, f"INV-TEST-004: {reason}"


_MODE_SHORT = {"cold": "cold", "cold-e2e": "cold", "warm": "warm",
               "warm-jit": "warm", "phase": "phase",
               "phase-split": "phase"}


def _cell_mode(cell: dict) -> str | None:
    """Normalized execution mode (cold/warm/phase) or None if untagged."""
    raw = cell.get("execution_mode") or cell.get("mode")
    return _MODE_SHORT.get(raw) if isinstance(raw, str) else None


def _mode_geo(cells: list, mode: str) -> float | None:
    vals = [float(c["ratio_target_over_native"]) for c in cells
            if _cell_mode(c) == mode]
    return (float(math.exp(sum(math.log(v) for v in vals) / len(vals)))
            if vals else None)


def _check_ratio_consistency(cell: dict) -> str | None:
    """Refusal reason when a paired ratio disagrees with its timings."""
    native_ms = cell.get("native_ms")
    target_ms = cell.get("target_ms")
    ratio = cell.get("ratio_target_over_native")
    for name, value in (("native_ms", native_ms),
                        ("target_ms", target_ms),
                        ("ratio_target_over_native", ratio)):
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value <= 0):
            return (f"{name} is not a finite positive timing/ratio; "
                    "refusing ingest")
    expected = float(target_ms) / float(native_ms)  # type: ignore[arg-type]
    if abs(float(ratio) - expected) > _RATIO_TOLERANCE * max(1.0, expected):
        return ("ratio_target_over_native disagrees with "
                "target_ms/native_ms: mismatched outputs or fabricated "
                "timings suspected; refusing ingest")
    return None


def _check_stdout_digests(cell: dict) -> str | None:
    """Refusal reason when pinned per-side stdout digests diverge."""
    for native_key, target_key in dash.STDOUT_DIGEST_PAIRS:
        native_out = cell.get(native_key)
        target_out = cell.get(target_key)
        if native_out is None and target_out is None:
            continue
        if native_out != target_out:
            return (f"{native_key} != {target_key}: stdout digests "
                    "differ between native and target; refusing ingest")
    return None


def _check_canonical_pin(cell: dict, where: str, sha: object,
                         expected: object) -> str | None:
    """Refuse adapted denominators: per-side/provenance pins must agree."""
    mode = cell.get("provenance_mode")
    if mode is not None and mode != cmb.PROVENANCE_MODE_CANONICAL:
        return (f"{where}: provenance_mode {mode!r} is not "
                f"{cmb.PROVENANCE_MODE_CANONICAL!r}: adapted native "
                "denominators are refused; refusing ingest")
    for side_key in ("native_source_sha256", "target_source_sha256",
                     "native_sha256", "target_sha256"):
        side = cell.get(side_key)
        if side is not None and side != sha:
            return (f"{where}: {side_key} {side!r} diverges from "
                    "canonical_source_sha256: adapted native "
                    "denominator suspected; refusing ingest")
    if expected is not None and sha != expected:
        return (f"{where}: canonical_source_sha256 does not match the "
                "committed canonical .hs SHA-256: non-canonical "
                "provenance; refusing ingest")
    return None


def _check_paired_cell(cell: dict, where: str) -> str | None:
    """Refusal reason for an invalid ``paired`` linux9 cell, else None."""
    sha = cell.get("canonical_source_sha256")
    if not isinstance(sha, str) or not _SHA256_HEX_RE.match(sha):
        return (f"{where}: missing or malformed canonical_source_sha256: "
                "same-source provenance is required; refusing ingest")
    if cell.get("seeded_canary_passed") is not True:
        return (f"{where}: seeded_canary_passed is not True: identical "
                "argv, byte-identical stdout on two distinct seeds, and "
                "seed-varying output are required; refusing ingest")
    problem = _check_stdout_digests(cell)
    if problem is not None:
        return f"{where}: {problem}"
    return _check_ratio_consistency(cell)


def _check_gap_cell(cell: dict, where: str) -> str | None:
    """Refusal reason for an invalid gap cell, else None."""
    sha = cell.get("canonical_source_sha256")
    if not isinstance(sha, str) or not _SHA256_HEX_RE.match(sha):
        return (f"{where}: missing or malformed canonical_source_sha256 "
                "on a gap cell; refusing ingest")
    for metric in ("native_ms", "target_ms", "ratio_target_over_native"):
        if metric in cell and cell[metric] is not None:
            return (f"{where}: gap cell carries {metric}: honest gaps "
                    "record no timings; refusing ingest")
    note = cell.get("note")
    if not isinstance(note, str) or not note:
        return (f"{where}: gap cell lacks an honest note naming the "
                "missing toolchain; refusing ingest")
    return None


def verify_receipt(receipt: object) -> tuple[dict | None, str]:
    """Verify a linux9 stratified receipt; return ``(verdict, reason)``.

    ``(None, reason)`` is the fail-closed refusal: the caller must not
    touch the history ledger. ``(verdict, reason)`` carries the
    verified per-cell verdicts plus the snapshot payload to merge.
    """
    if not isinstance(receipt, dict):
        return _refuse("receipt is not a JSON object; refusing ingest")
    if receipt.get("schema") != RECEIPT_SCHEMA:
        return _refuse(
            f"receipt schema {receipt.get('schema')!r} is not "
            f"{RECEIPT_SCHEMA!r}; refusing ingest")
    markers = dash.payload_has_synthetic_markers(receipt)
    if markers:
        return _refuse(
            f"synthetic-corpus fingerprints {markers} in stratified "
            "receipt: hand-emitted kernels are never ingested; "
            "refusing ingest")
    platform = receipt.get("platform")
    if platform != CANONICAL_PLATFORM:
        return _refuse(
            f"platform {platform!r} is not {CANONICAL_PLATFORM!r}: "
            "stratified linux9 receipts never merge off-platform "
            "measurements; refusing ingest")
    host_platform = normalize_platform(None, receipt.get("host"))
    if host_platform != "unknown" and host_platform != CANONICAL_PLATFORM:
        return _refuse(
            f"host {receipt.get('host')!r} identifies foreign platform "
            f"{host_platform!r} but receipt claims "
            f"{CANONICAL_PLATFORM!r}: foreign-host measurements never "
            "merge into the linux9 trendline; refusing ingest")
    commit = receipt.get("commit")
    if (not isinstance(commit, str) or not commit.strip()
            or commit.strip().lower() in ("unknown", "unrecorded")):
        return _refuse(
            f"commit {commit!r} does not pin a real git SHA: "
            "commit=unknown receipts never touch perf-history.json; "
            "refusing ingest")
    receipt_mode = receipt.get("provenance_mode")
    if receipt_mode is None and isinstance(receipt.get("provenance"), dict):
        receipt_mode = receipt["provenance"].get("provenance_mode")
    if receipt_mode is not None and receipt_mode != (
            cmb.PROVENANCE_MODE_CANONICAL):
        return _refuse(
            f"provenance_mode {receipt_mode!r} is not "
            f"{cmb.PROVENANCE_MODE_CANONICAL!r}: adapted native "
            "denominators are refused; refusing ingest")
    try:
        expected_hashes = dash.canonical_source_hashes() or {}
    except Exception:  # noqa: BLE001 -- unresolved suite: format gate only
        expected_hashes = {}
    cells = receipt.get("cells")
    if not isinstance(cells, list) or not cells:
        return _refuse("receipt carries no cells; nothing proven, "
                       "refusing ingest")
    counts = receipt.get("counts")
    if isinstance(counts, dict) and counts.get("cells") != len(cells):
        return _refuse(
            f"receipt counts.cells={counts.get('cells')} disagrees with "
            f"{len(cells)} cell records; refusing ingest")

    verdict_cells: list[dict] = []
    seen: set[str] = set()
    bench_sha: dict[str, str] = {}
    for index, cell in enumerate(cells):
        where = f"cell #{index}"
        if not isinstance(cell, dict):
            return _refuse(f"{where} is not an object; refusing ingest")
        status = cell.get("status")
        if status not in KNOWN_STATUSES:
            return _refuse(
                f"{where} has unknown status {status!r}; refusing ingest")
        benchmark = cell.get("benchmark")
        tier = cell.get("tier")
        variant = cell.get("variant")
        if not benchmark or not tier or not variant:
            return _refuse(
                f"{where} misses benchmark/tier/variant; refusing ingest")
        if variant not in runner.MATRIX_VARIANTS:
            return _refuse(
                f"{where} names unknown variant {variant!r}; "
                "refusing ingest")
        if tier not in runner.STRATIFIED_TIERS:
            return _refuse(
                f"{where} names unknown tier {tier!r}; refusing ingest")
        raw_mode = cell.get("execution_mode") or cell.get("mode")
        if raw_mode is not None and _cell_mode(cell) is None:
            return _refuse(
                f"{where} names unknown execution mode {raw_mode!r}; "
                "refusing ingest")
        workload_tag = _cell_workload_tag(cell)
        key = (f"{benchmark}:{workload_tag}:{tier}:{variant}"
               if workload_tag else f"{benchmark}:{tier}:{variant}")
        if _cell_mode(cell) is not None:
            # Cold and warm cells for one variant are distinct
            # measurements; conflating them under one key would merge
            # cold-e2e cost into the warm geomean (or vice versa).
            key = f"{key}:{_cell_mode(cell)}"
        if key in seen:
            return _refuse(
                f"{where} duplicates stratified cell {key!r}; "
                "refusing ingest")
        seen.add(key)
        sha_raw = cell.get("canonical_source_sha256")
        if isinstance(sha_raw, str) and _SHA256_HEX_RE.match(sha_raw):
            prior_sha = bench_sha.get(str(benchmark))
            if prior_sha is not None and prior_sha != sha_raw:
                return _refuse(
                    f"{where} ({key}): canonical_source_sha256 diverges "
                    f"from the {benchmark!r} native denominator SHA: "
                    "adapted/non-canonical provenance; refusing ingest")
            bench_sha[str(benchmark)] = sha_raw
            expected = expected_hashes.get(f"{benchmark}:{variant}")
            if expected is None:
                expected = expected_hashes.get(str(benchmark))
            problem = _check_canonical_pin(
                cell, f"{where} ({key})", sha_raw, expected)
            if problem is not None:
                return _refuse(problem)
        verdict = cmb.cell_verdict(status)
        entry: dict = {
            "benchmark": benchmark,
            "tier": tier,
            "variant": variant,
            "verdict": verdict,
            "cell_key": key,
        }
        if verdict == cmb.VERDICT_OK:
            problem = _check_paired_cell(cell, f"{where} ({key})")
            if problem is not None:
                return _refuse(problem)
            entry["canonical_source_sha256"] = cell[
                "canonical_source_sha256"]
            entry["native_ms"] = cell["native_ms"]
            entry["target_ms"] = cell["target_ms"]
            entry["ratio_target_over_native"] = cell[
                "ratio_target_over_native"]
            if _cell_mode(cell) is not None:
                entry["execution_mode"] = cell.get(
                    "execution_mode") or cell.get("mode")
        elif verdict == cmb.VERDICT_UNSUPPORTED:
            if status != cmb.STATUS_GAP:
                return _refuse(
                    f"{where} ({key}): status {status!r} is not an "
                    "honest stratified gap; refusing ingest")
            problem = _check_gap_cell(cell, f"{where} ({key})")
            if problem is not None:
                return _refuse(problem)
            entry["canonical_source_sha256"] = cell[
                "canonical_source_sha256"]
            entry["note"] = str(cell.get("note", ""))
        else:
            if cell.get("ratio_target_over_native") is not None:
                return _refuse(
                    f"{where} ({key}): status {status!r} carries a "
                    "ratio without pairing; refusing ingest")
            sha = cell.get("canonical_source_sha256")
            if sha is not None and (
                    not isinstance(sha, str)
                    or not _SHA256_HEX_RE.match(sha)):
                return _refuse(
                    f"{where} ({key}): malformed "
                    "canonical_source_sha256; refusing ingest")
            if sha is not None:
                entry["canonical_source_sha256"] = sha
            entry["note"] = str(cell.get("note", ""))
        verdict_cells.append(entry)

    ok_cells = [c for c in verdict_cells
                if c["verdict"] == cmb.VERDICT_OK]
    verdict_counts = {
        cmb.VERDICT_OK: sum(1 for c in verdict_cells
                            if c["verdict"] == cmb.VERDICT_OK),
        cmb.VERDICT_UNSUPPORTED: sum(
            1 for c in verdict_cells
            if c["verdict"] == cmb.VERDICT_UNSUPPORTED),
        cmb.VERDICT_COMPILE_ERROR: sum(
            1 for c in verdict_cells
            if c["verdict"] == cmb.VERDICT_COMPILE_ERROR),
    }
    if isinstance(counts, dict):
        expected_counts = {
            "paired": sum(1 for c in cells
                          if isinstance(c, dict)
                          and c.get("status") == cmb.STATUS_PAIRED),
            "unsupported_canonical_gap": sum(
                1 for c in cells if isinstance(c, dict)
                and c.get("status") == cmb.STATUS_GAP),
        }
        for key, expected in expected_counts.items():
            if key in counts and counts[key] != expected:
                return _refuse(
                    f"receipt counts.{key}={counts[key]!r} disagrees "
                    f"with {expected} cell record(s): partial receipt; "
                    "refusing ingest")
        claimed_verdicts = counts.get("verdict_counts")
        if isinstance(claimed_verdicts, dict):
            for key, expected in verdict_counts.items():
                if key in claimed_verdicts and (
                        claimed_verdicts[key] != expected):
                    return _refuse(
                        f"receipt counts.verdict_counts.{key}="
                        f"{claimed_verdicts[key]!r} disagrees with "
                        f"{expected}: partial receipt; refusing ingest")
    verdict = {
        "cells": verdict_cells,
        "ok_cells": ok_cells,
        "verdict_counts": verdict_counts,
        "platform": CANONICAL_PLATFORM,
    }
    return verdict, (f"verified {len(verdict_cells)} stratified cell(s): "
                     f"{verdict_counts[cmb.VERDICT_OK]} ok, "
                     f"{verdict_counts[cmb.VERDICT_UNSUPPORTED]} "
                     "unsupported, "
                     f"{verdict_counts[cmb.VERDICT_COMPILE_ERROR]} "
                     "compile_error")


def build_snapshot(receipt: dict, verdict: dict) -> dict:
    """Assemble the ``perf-history.json`` snapshot for verified cells."""
    ok_cells = verdict["ok_cells"]
    ratios = [float(c["ratio_target_over_native"]) for c in ok_cells]
    try:
        summary = dash.summarize_ratios(ratios)
        geomean = summary.get("geomean")
        median = summary.get("median")
    except (ValueError, AttributeError):
        geomean, median = None, None
    stamp = receipt.get("timestamp")
    if not isinstance(stamp, str) or not stamp:
        stamp = datetime.datetime.now(
            datetime.timezone.utc).isoformat()
    digest = hashlib.sha256(
        json.dumps(verdict["cells"], sort_keys=True,
                   default=str).encode()).hexdigest()[:16]
    snapshot_id = f"linux9-stratified-{stamp}-{digest}"
    history_cells: dict = {}
    for cell in ok_cells:
        key = cell.get("cell_key") or (
            f"{cell['benchmark']}:{cell['tier']}:{cell['variant']}"
        )
        history_cells[key] = {
            "benchmark": cell["benchmark"],
            "tier": cell["tier"],
            "variant": cell["variant"],
            "platform": CANONICAL_PLATFORM,
            "native_ms": cell["native_ms"],
            "target_ms": cell["target_ms"],
            "ratio_target_over_native": cell[
                "ratio_target_over_native"],
            "canonical_source_sha256": cell[
                "canonical_source_sha256"],
        }
        if _cell_mode(cell) is not None:
            history_cells[key]["execution_mode"] = cell.get(
                "execution_mode") or cell.get("mode")
    cold_geo = _mode_geo(ok_cells, "cold")
    warm_geo = _mode_geo(ok_cells, "warm")
    any_tagged = any(_cell_mode(c) is not None for c in ok_cells)
    return {
        "id": snapshot_id,
        "timestamp": stamp,
        "commit": str(receipt.get("commit", "unknown")),
        "label": f"linux9-stratified-perf ({CANONICAL_PLATFORM})",
        "platform": CANONICAL_PLATFORM,
        "method": {
            "runner": "run_linux9_stratified_perf",
            "provenance_mode": cmb.PROVENANCE_MODE_CANONICAL,
            "tiers": receipt.get("invocation", {}).get("tiers", []),
            "variants": receipt.get("invocation", {}).get("variants", []),
        },
        "host": receipt.get("host"),
        "suite_summary": {
            "paired_cells": len(ok_cells),
            "geomean_ratio": geomean,
            # Clean cold/warm split: when cells carry execution modes
            # the warm key is the warm-only geomean (never cold cells
            # renamed warm); untagged legacy receipts keep the overall
            # wall-clock geomean under the warm key so they still trend.
            "geomean_cold_ratio": cold_geo,
            "geomean_by_mode": {"cold": cold_geo, "warm": warm_geo,
                                "phase": _mode_geo(ok_cells, "phase")},
            "geomean_warm_ratio": warm_geo if any_tagged else geomean,
            "median_ratio": median,
        },
        "cells": history_cells,
    }


def _require_topline_completeness(receipt: dict, verdict: dict,
                                history_path: object) -> str | None:
    """Refuse incomplete or uncommitted receipts on the top-line ledger.

    A receipt with commit missing/'unknown'/'unrecorded' or zero paired JVM
    cells ('temurin-jar'/'graal-jar') cannot overwrite top-line perf-history.json
    (Decision #3 INV-TEST-004/005).
    """
    try:
        is_topline = (Path(str(history_path)).resolve()
                      == HISTORY_DEFAULT.resolve()
                      or Path(str(history_path)).name
                      == HISTORY_DEFAULT.name)
    except OSError:
        is_topline = Path(str(history_path)).name == HISTORY_DEFAULT.name
    if not is_topline:
        return None
    commit = str(receipt.get("commit") or "").strip()
    if not commit or commit.lower() in ("unknown", "unrecorded"):
        return ("INV-TEST-004/005: refusing top-line perf-history.json ingest "
                f"with commit={commit!r}; pin a real git SHA")
    jvm_variants = {"temurin-jar", "graal-jar"}
    if not any(c.get("variant") in jvm_variants for c in verdict.get("ok_cells", [])):
        return ("INV-TEST-004/005: refusing top-line perf-history.json ingest "
                "with 0 paired JVM cells (native-only runs belong in a separate "
                "ledger or after JVM provisioning)")
    return None


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        description="Fail-closed ingest of a Linux9 stratified perf "
                    "receipt into perf-history.json (INV-TEST-004).")
    ap.add_argument("--in", dest="receipt_in", required=True,
                    help="stratified receipt JSON from "
                         "run_linux9_stratified_perf.py")
    ap.add_argument("--history", default=str(HISTORY_DEFAULT),
                    help="perf-history.json ledger to merge into")
    ap.add_argument("--dry-run", action="store_true",
                    help="verify only; never write the ledger")
    return ap


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    try:
        receipt = json.loads(
            Path(args.receipt_in).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        print(f"ingest_linux9_stratified_perf: cannot read receipt: "
              f"{exc}", file=sys.stderr)
        return 2
    verdict, reason = verify_receipt(receipt)
    if verdict is None:
        print(f"ingest_linux9_stratified_perf: {reason}",
              file=sys.stderr)
        return 2
    if not verdict["ok_cells"]:
        print(f"ingest_linux9_stratified_perf: {reason}; no paired "
              f"cells, ledger untouched")
        return 0
    topline_err = _require_topline_completeness(receipt, verdict, args.history)
    if topline_err is not None:
        print(f"ingest_linux9_stratified_perf: {topline_err}", file=sys.stderr)
        return 2
    if args.dry_run:
        print(f"ingest_linux9_stratified_perf: {reason} (dry-run, "
              f"ledger untouched)")
        return 0
    try:
        history = dash.load_history(args.history)
    except ValueError as exc:
        print(f"ingest_linux9_stratified_perf: refusing ledger: "
              f"{exc}", file=sys.stderr)
        return 2
    snapshot = build_snapshot(receipt, verdict)
    try:
        dash.upsert_snapshot(history, snapshot)
    except ValueError as exc:
        print(f"ingest_linux9_stratified_perf: refusing snapshot: "
              f"{exc}", file=sys.stderr)
        return 2
    dash.save_history(args.history, history)
    print(f"ingest_linux9_stratified_perf: {reason} -> "
          f"{args.history} snapshot {snapshot['id']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
