#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed ingest of a canonical multibackend campaign receipt.

Reads one receipt written by ``scripts/run_canonical_multibackend.py``
(``ghcjvm-canonical-multibackend-receipt-v1``), re-verifies every cell
against the committed canonical ``.hs`` sources on disk, and writes one
NEW wave-verdict file (``ghcjvm-canonical-wave-verdict-v1``) with a
deterministic per-cell verdict:

- ``ok`` -- paired cell: identical source hashes on both sides matching
  the committed ``.hs`` bytes, byte-identical stdout, a passing 2-seed
  canary, and both timings recorded (ratio present);
- ``unsupported`` -- honest compiler refusal
  (``unsupported-canonical-gap`` with a ``CANONICAL_COMPILE_UNSUPPORTED
  stage=...`` note, no timings recorded);
- ``compile_error`` -- every other terminal runner status, carrying no
  ratio.

Refusal is fail-closed (exit 2, no output file): tampered
``canonical_source_sha256``, a native/target source-hash divergence, a
missing/failing 2-seed canary, a stdout-mismatch cell (flag or pinned
per-side stdout digests) masquerading as paired, timings on a
non-paired cell, an unknown cell status, synthetic-corpus fingerprints
anywhere in the receipt, or zero cells. A receipt whose only cells are
honest gaps still ingests (exit 0, all ``unsupported``): an honest gap
is a verified outcome, not a verification failure.

This script never touches ``perf-history.json``, any
``*-summary.json``, or ``PERF-DASHBOARD.md``: dashboard ingestion is
owned by integration. Protected names are refused.
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import math
import platform as _platform
import re
import sys
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parent
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash
import run_canonical_multibackend as cmb

RECEIPT_SCHEMA = "ghcjvm-canonical-multibackend-receipt-v1"
VERDICT_SCHEMA = "ghcjvm-canonical-wave-verdict-v1"

KNOWN_STATUSES = frozenset({
    cmb.STATUS_PAIRED,
    cmb.STATUS_GAP,
    cmb.STATUS_NATIVE_FAILED,
    cmb.STATUS_MISMATCH,
    cmb.STATUS_TARGET_EXEC_FAILED,
    cmb.STATUS_TIMEOUT,
    # WasmGC worker-entry legs (see Note [WasmGC worker-entry live
    # legs] in ``run_canonical_multibackend.py``): ``wasm-invoke-ok``
    # is live worker-entry execution proof (verdict ``ok`` without a
    # pairing ratio); ``runtime-unavailable`` is the honest host gap
    # (verdict ``compile_error``). Without these, any campaign
    # receipt mixing WasmGC fallback cells with paired cells would be
    # refused wholesale and no ratio could ingest.
    cmb.STATUS_WASM_INVOKE_OK,
    cmb.STATUS_RUNTIME_UNAVAILABLE,
})

_SHA256_HEX_RE = re.compile(r"\A[0-9a-f]{64}\Z")

# Note [Platform stratification]: perf comparison history is stratified
# by canonical platform so ``x86_64-linux`` and ``aarch64-darwin``
# snapshots never mix in trendlines, deltas, or headline summaries.
# Supported canonical platforms are ``aarch64-darwin`` and
# ``x86_64-linux``. An omitted ``platform`` is inferred cleanly from the
# runner ``host`` (``aarch64-darwin*`` / ``darwin-*`` and
# ``x86_64-linux*`` / ``linux-*``); anything unrecognizable falls back
# to ``"unknown"``. An EXPLICIT malformed/unknown platform is refused
# fail-closed (``ValueError`` here, non-zero exit in ``main``).
_CANONICAL_PLATFORMS = ("aarch64-darwin", "x86_64-linux")

# Note [Linux-9 canonical pair targets]: the stratified Linux-9 sweep
# pairs the shared native denominator against these five variants on
# ``x86_64-linux``. Wave receipts may also carry the multibackend
# runner targets (``clr``/``wasmgc``/``llvm-pb``), so membership here
# is documentation/stratification, not an allowlist: every target
# faces the identical INV-TEST-004 same-source SHA-256 gate below.
CANONICAL_PAIR_TARGETS = ("stock", "ghc-ng-ncg", "ghc-ng-llvm",
                          "temurin-jar", "graal-jar")

_RATIO_TOLERANCE = 1e-6


def receipt_platform(receipt: object) -> str | None:
    """Canonical platform a receipt itself declares, else None.

    Explicit ``platform`` wins; otherwise the platform is derived
    from ``host`` via :func:`normalize_platform`. Returns None when
    neither yields a canonical platform. Raises ``ValueError`` for an
    explicit malformed ``platform`` or an explicit-platform/host
    derivation conflict (callers fail closed).
    """
    if not isinstance(receipt, dict):
        return None
    explicit = receipt.get("platform")
    host_derived = normalize_platform(None, receipt.get("host"))
    if explicit is None:
        return host_derived if host_derived in _CANONICAL_PLATFORMS else None
    declared = normalize_platform(explicit, None)  # raises if malformed
    if host_derived in _CANONICAL_PLATFORMS and host_derived != declared:
        raise ValueError(
            f"receipt platform {declared!r} conflicts with host-derived "
            f"platform {host_derived!r}; refusing ingest")
    return declared


def normalize_platform(platform: object, host: object) -> str:
    """Canonical platform derivation (see Note [Platform stratification]).

    Returns ``"aarch64-darwin"``, ``"x86_64-linux"``, or ``"unknown"``.
    Raises ``ValueError`` only for an explicit malformed/unknown
    *platform*; a missing/foreign *host* with no explicit platform
    falls back to ``"unknown"`` and never raises.
    """
    if platform is not None:
        text = platform.strip().lower() if isinstance(platform, str) else ""
        if text in _CANONICAL_PLATFORMS:
            return text
        raise ValueError(
            f"unknown platform {platform!r}: expected one of "
            f"{list(_CANONICAL_PLATFORMS)}")
    text = host.strip().lower() if isinstance(host, str) else ""
    if (text.startswith("aarch64-darwin") or text.startswith("darwin-")
            or text == "darwin"):
        return "aarch64-darwin"
    if (text.startswith("x86_64-linux") or text.startswith("linux-")
            or text == "linux"):
        return "x86_64-linux"
    return "unknown"


def _local_platform_hint() -> str:
    """Best-effort local host hint from ``platform``/``sys`` (never raises)."""
    try:
        machine = _platform.machine().strip().lower()
    except Exception:  # noqa: BLE001 -- hint only, never fail-closed
        machine = ""
    system = sys.platform.strip().lower()
    if system == "darwin" and machine in ("arm64", "aarch64"):
        return "aarch64-darwin-local"
    if system.startswith("linux") and machine == "x86_64":
        return "x86_64-linux-local"
    return ""


PROTECTED_EXACT = frozenset({"perf-history.json", "PERF-DASHBOARD.md"})


def is_protected_output(path: Path) -> bool:
    name = path.name
    return name in PROTECTED_EXACT or name.endswith("-summary.json")


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def _refuse(reason: str) -> tuple[None, str]:
    return None, f"INV-TEST-004: {reason}"


def ingest_receipt(receipt: object, suite_root: Path,
                   manifest_path: Path) -> tuple[dict | None, str]:
    """Verify a campaign receipt; return ``(verdict_doc, reason)``.

    ``(None, reason)`` is the fail-closed refusal: the caller must not
    write any output. ``(verdict_doc, reason)`` is the verified
    wave-verdict document (per-cell ``ok`` | ``unsupported`` |
    ``compile_error``), safe to write.
    """
    if not isinstance(receipt, dict):
        return _refuse("receipt is not a JSON object; refusing ingest")
    if receipt.get("schema") != RECEIPT_SCHEMA:
        return _refuse(
            f"receipt schema {receipt.get('schema')!r} is not "
            f"{RECEIPT_SCHEMA!r}; refusing ingest")
    try:
        declared_platform = receipt_platform(receipt)
    except ValueError as exc:
        return _refuse(str(exc))
    markers = dash.payload_has_synthetic_markers(receipt)
    if markers:
        return _refuse(
            f"synthetic-corpus fingerprints {markers} in campaign "
            "receipt: hand-emitted kernels are never ingested; "
            "refusing ingest")
    cells = receipt.get("cells")
    if not isinstance(cells, list) or not cells:
        return _refuse("receipt carries no cells; nothing proven, "
                       "refusing ingest")
    counts = receipt.get("counts")
    if isinstance(counts, dict) and counts.get("cells") != len(cells):
        return _refuse(
            f"receipt counts.cells={counts.get('cells')} disagrees with "
            f"{len(cells)} cell records; refusing ingest")
    try:
        expected_hashes = dash.canonical_source_hashes(
            suite_root=suite_root, manifest_path=manifest_path)
    except Exception as exc:  # noqa: BLE001 -- fail closed, never accept
        return _refuse(f"cannot resolve committed canonical hashes: {exc}")

    verdict_cells: list[dict] = []
    ok_hashes: dict[str, str] = {}
    for index, cell in enumerate(cells):
        where = f"cell #{index}"
        if not isinstance(cell, dict):
            return _refuse(f"{where} is not an object; refusing ingest")
        status = cell.get("status")
        if status not in KNOWN_STATUSES:
            return _refuse(
                f"{where} has unknown status {status!r}; refusing ingest")
        claimed_verdict = cell.get("verdict")
        verdict = cmb.cell_verdict(status)
        if claimed_verdict is not None and claimed_verdict != verdict:
            return _refuse(
                f"{where} claims verdict {claimed_verdict!r} for status "
                f"{status!r} (want {verdict!r}); refusing ingest")
        benchmark = cell.get("benchmark")
        variant = cell.get("variant", "default")
        target = cell.get("target")
        key = f"{benchmark}:{variant}"
        source = cell.get("source")
        if not benchmark or not target or not source:
            return _refuse(
                f"{where} misses benchmark/target/source; refusing ingest")
        try:
            observed = sha256_file(Path(str(source)))
        except OSError as exc:
            return _refuse(
                f"{where} ({key}/{target}): cannot hash canonical "
                f"source {source}: {exc}; refusing ingest")
# Note [B3 single-lookup canonical hash]: the old
        # ``dict.get(key, dict.get(fallback))`` evaluated the fallback lookup
        # on every cell even on exact-key hits. The ``in`` test keeps the
        # exact same resolution order (exact ``benchmark:variant`` key, then
        # bare ``benchmark``) with one lookup on the hot path.
        if key in expected_hashes:
            expected = expected_hashes[key]
        else:
            expected = expected_hashes.get(str(benchmark))
        if expected is None:
            return _refuse(
                f"{where} ({key}/{target}): no committed canonical .hs "
                "resolves for this cell; refusing unpaired claim")
        if observed != expected:
            return _refuse(
                f"{where} ({key}/{target}): on-disk canonical source no "
                "longer matches the committed suite hash; refusing ingest")
        claimed_sha = cell.get("canonical_source_sha256")
        if claimed_sha is not None and claimed_sha != observed:
            return _refuse(
                f"{where} ({key}/{target}): canonical_source_sha256 "
                f"{claimed_sha!r} does not match the verified canonical "
                "source SHA-256; refusing ingest")
        entry: dict = {
            "benchmark": benchmark,
            "variant": variant,
            "target": target,
            "verdict": verdict,
            "canonical_source_sha256": observed,
        }
        if verdict == cmb.VERDICT_OK:
            if status == cmb.STATUS_WASM_INVOKE_OK:
                problem = _check_worker_cell(cell, observed)
                if problem is not None:
                    return _refuse(f"{where} ({key}/{target}): {problem}")
                entry["target_ms"] = cell["target_ms"]
                entry["wasm_executor"] = str(cell.get("wasm_executor",
                                                     "unknown"))
                entry["note"] = (
                    "wasm-invoke-ok: live worker-entry execution proof "
                    "(distinct outputs on two seeds); no argv/stdout "
                    "denominator exists, so no ratio is paired.")
                ok_hashes[key] = observed
            else:
                problem = _check_paired_cell(cell, observed)
                if problem is not None:
                    return _refuse(f"{where} ({key}/{target}): {problem}")
                entry["native_ms"] = cell["native_ms"]
                entry["target_ms"] = cell["target_ms"]
                entry["ratio_target_over_native"] = cell[
                    "ratio_target_over_native"]
                ok_hashes[key] = observed
        elif verdict == cmb.VERDICT_UNSUPPORTED:
            problem = _check_gap_cell(cell, observed)
            if problem is not None:
                return _refuse(f"{where} ({key}/{target}): {problem}")
            entry["note"] = str(cell.get("note", ""))
        else:
            if "ratio_target_over_native" in cell:
                return _refuse(
                    f"{where} ({key}/{target}): status {status!r} "
                    "carries a ratio without pairing; refusing ingest")
            for timing in ("native_ms", "target_ms"):
                if timing in cell:
                    return _refuse(
                        f"{where} ({key}/{target}): status {status!r} "
                        f"carries {timing} without pairing; refusing ingest")
            for side in ("native_source_sha256", "target_source_sha256"):
                claimed = cell.get(side)
                if claimed is not None and claimed != observed:
                    return _refuse(
                        f"{where} ({key}/{target}): {side} does not "
                        "match the canonical source; refusing ingest")
            entry["note"] = str(cell.get("note", ""))
        verdict_cells.append(entry)

# Note [B3 single-pass verdict tally]: the old code scanned
    # ``verdict_cells`` three times (once per verdict). One fold collects
    # the same three counters; key order and values are unchanged.
    verdict_counts = {
        cmb.VERDICT_OK: 0,
        cmb.VERDICT_UNSUPPORTED: 0,
        cmb.VERDICT_COMPILE_ERROR: 0,
    }
    for _entry in verdict_cells:
        _verdict = _entry["verdict"]
        if _verdict in verdict_counts:
            verdict_counts[_verdict] += 1
    doc = {
        "schema": VERDICT_SCHEMA,
        "timestamp": datetime.datetime.now(
            datetime.timezone.utc).isoformat(),
        "receipt_schema": RECEIPT_SCHEMA,
        "provenance": {
            "provenance_mode": cmb.PROVENANCE_MODE_CANONICAL,
            "canonical_source_sha256": ok_hashes,
        },
        "counts": {
            "cells": len(verdict_cells),
            "verdict_counts": verdict_counts,
        },
        "note": ("Every paired ok cell compiled the EXACT SAME "
                 "canonical .hs on both sides (SHA-256 verified against "
                 "the committed suite), ran with identical argv, "
                 "produced byte-identical stdout on two distinct "
                 "seeds, and recorded both timings. Worker-entry ok "
                 "cells (wasm-invoke-ok) prove live worker-entry "
                 "execution with distinct outputs on two seeds but "
                 "carry no argv/stdout denominator and no ratio. "
                 "Unsupported cells are honest compiler refusals; "
                 "compile_error cells carry no ratio."),
        "cells": verdict_cells,
    }
    if declared_platform is not None:
        doc["platform"] = declared_platform
    return doc, (f"ingested {len(verdict_cells)} verified cell(s): "
                 f"{verdict_counts[cmb.VERDICT_OK]} ok, "
                 f"{verdict_counts[cmb.VERDICT_UNSUPPORTED]} unsupported, "
                 f"{verdict_counts[cmb.VERDICT_COMPILE_ERROR]} "
                 "compile_error")


def _valid_timing(value: object) -> bool:
    """True iff ``value`` is a finite, non-bool, non-negative number.

    ``NaN``/``inf`` timings (accepted by Python's JSON parser) and
    ``bool`` (an ``int`` subclass) must never pass: every comparison
    against ``NaN`` is false, so a bare ``value < 0`` guard lets a
    fabricated ``NaN`` ratio/timing ingest as a proven measurement.
    """
    return (isinstance(value, (int, float)) and not isinstance(value, bool)
            and math.isfinite(float(value)) and value >= 0)


def _check_paired_cell(cell: dict, observed: str) -> str | None:
    """Return a refusal reason for an invalid ``ok`` cell, else None."""
    if cell.get("native_source_sha256") != cell.get("target_source_sha256"):
        return ("native_source_sha256 != target_source_sha256: native "
                "and target compiled different sources; refusing ingest")
    for side in ("native_source_sha256", "target_source_sha256"):
        if cell.get(side) != observed:
            return (f"{side} does not match the verified canonical "
                    "source; refusing ingest")
    for flag in ("same_argv", "stdout_byte_identical"):
        if cell.get(flag) is not True:
            return (f"{flag} is not True: identical argv and "
                    "byte-identical stdout are required; refusing ingest")
    if cell.get("seeded_canary_passed") is not True:
        return ("seeded_canary_passed is not True: the 2-seed "
                "anti-prebaking canary is required; refusing ingest")
    seeds = cell.get("seeded_canary_seeds")
    if (not isinstance(seeds, list) or len(seeds) < 2
            or seeds[0] == seeds[1]):
        return ("seeded_canary_seeds does not name two distinct seeds; "
                "refusing ingest")
    for native_key, target_key in dash.STDOUT_DIGEST_PAIRS:
        native_stdout = cell.get(native_key)
        target_stdout = cell.get(target_key)
        if native_stdout is None and target_stdout is None:
            continue
        if native_stdout != target_stdout:
            return (f"{native_key} != {target_key}: stdout digests "
                    "differ between native and target; refusing ingest")
    for metric in ("native_ms", "target_ms"):
        if not _valid_timing(cell.get(metric)):
            return (f"{metric} is not a valid timing; refusing ingest")
    if cell["native_ms"] == 0:
        return ("native_ms is zero: no ratio can be proven; "
                "refusing ingest")
    ratio = cell.get("ratio_target_over_native")
    if not _valid_timing(ratio):
        return "ratio_target_over_native is not a valid ratio; refusing ingest"
    expected_ratio = float(cell["target_ms"]) / float(cell["native_ms"])
    if abs(float(ratio) - expected_ratio) > _RATIO_TOLERANCE * max(
            1.0, expected_ratio):
        return ("ratio_target_over_native disagrees with "
                "target_ms/native_ms: mismatched outputs or fabricated "
                "timings suspected; refusing ingest")
    return None


def _check_worker_cell(cell: dict, observed: str) -> str | None:
    """Return a refusal reason for an invalid ``wasm-invoke-ok`` cell."""
    if cell.get("target_source_sha256") != observed:
        return ("target_source_sha256 does not match the verified "
                "canonical source; refusing ingest")
    if cell.get("wasm_invoke_ok") is not True:
        return ("wasm_invoke_ok is not True: only proven live "
                "worker-entry invocations ingest; refusing ingest")
    if cell.get("same_source") is not True:
        return ("same_source is not True: the worker entry must come "
                "from the EXACT SAME canonical .hs; refusing ingest")
    if not _valid_timing(cell.get("target_ms")):
        return "target_ms is not a valid timing; refusing ingest"
    if "ratio_target_over_native" in cell:
        return ("worker-entry cell carries ratio_target_over_native: no "
                "argv/stdout denominator exists for worker entries; "
                "refusing ingest")
    return None


def _check_gap_cell(cell: dict, observed: str) -> str | None:
    """Return a refusal reason for an invalid ``unsupported`` cell."""
    if cell.get("target_source_sha256") is not None:
        return ("gap cell carries a target_source_sha256: only the "
                "native side compiled; refusing ingest")
    if cell.get("native_source_sha256") != observed:
        return ("gap cell native_source_sha256 does not match the "
                "verified canonical source; refusing ingest")
    for metric in ("native_ms", "target_ms", "ratio_target_over_native"):
        if metric in cell:
            return (f"gap cell carries {metric}: honest gaps record no "
                    "timings; refusing ingest")
    note = cell.get("note")
    if not isinstance(note, str) or not note.startswith(
            "CANONICAL_COMPILE_UNSUPPORTED stage="):
        return ("gap cell lacks an honest CANONICAL_COMPILE_UNSUPPORTED "
                "stage note; refusing ingest")
    return None


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Fail-closed ingest of a canonical multibackend "
                    "campaign receipt into a wave-verdict file.")
    ap.add_argument("--receipt", required=True,
                    help="campaign receipt JSON from "
                         "run_canonical_multibackend.py")
    ap.add_argument("--out", required=True,
                    help="NEW wave-verdict JSON path (protected names "
                         "refused)")
    ap.add_argument("--suite", default="benchmarks/suite",
                    help="canonical suite root for hash verification")
    ap.add_argument("--manifest", default="benchmarks/suite/manifest.json",
                    help="suite manifest for hash verification")
    ap.add_argument("--platform", default=None,
                    help="canonical platform stamp for the verdict "
                         "('aarch64-darwin' or 'x86_64-linux'; default: "
                         "inferred from --host or the local machine; "
                         "anything else is refused fail-closed)")
    ap.add_argument("--host", default=None,
                    help="runner host used to infer --platform when it is "
                         "omitted (e.g. 'aarch64-darwin-3', "
                         "'x86_64-linux-9')")
    args = ap.parse_args(argv)

    try:
        cli_platform = (normalize_platform(args.platform, None)
                        if args.platform is not None else None)
    except ValueError as exc:
        print(f"ingest_wave_results: {exc}; refusing ingest",
              file=sys.stderr)
        return 2

    out_path = Path(args.out)
    if is_protected_output(out_path):
        print(f"ingest_wave_results: refusing protected output: {out_path}",
              file=sys.stderr)
        return 2
    try:
        receipt = json.loads(Path(args.receipt).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        print(f"ingest_wave_results: cannot read receipt: {exc}",
              file=sys.stderr)
        return 2
    try:
        declared_platform = receipt_platform(receipt)
    except ValueError as exc:
        print(f"ingest_wave_results: {exc}; refusing ingest",
              file=sys.stderr)
        return 2
    if cli_platform is not None and declared_platform is not None \
            and cli_platform != declared_platform:
        print(f"ingest_wave_results: --platform {cli_platform!r} conflicts "
              f"with receipt platform {declared_platform!r}; refusing "
              "ingest (stratification would mix platforms)",
              file=sys.stderr)
        return 2
    host_hint = (normalize_platform(None, args.host)
                 if args.host is not None else None)
    if (host_hint in _CANONICAL_PLATFORMS
            and declared_platform is not None
            and host_hint != declared_platform):
        print(f"ingest_wave_results: --host {args.host!r} implies platform "
              f"{host_hint!r}, conflicting with receipt platform "
              f"{declared_platform!r}; refusing ingest", file=sys.stderr)
        return 2
    if cli_platform is not None:
        stamped_platform = cli_platform
    elif declared_platform is not None:
        stamped_platform = declared_platform
    else:
        stamped_platform = normalize_platform(
            None, args.host or _local_platform_hint())
    doc, reason = ingest_receipt(
        receipt, Path(args.suite), Path(args.manifest))
    if doc is None:
        print(f"ingest_wave_results: {reason}", file=sys.stderr)
        return 2
    # Platform stratification stamp (INV-TEST-004 gates above are
    # untouched): every newly ingested verdict carries its canonical
    # platform so downstream history/dashboard grouping never mixes
    # ``x86_64-linux`` and ``aarch64-darwin`` measurements.
    doc["platform"] = stamped_platform
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(doc, indent=2) + "\n", encoding="utf-8")
    print(f"ingest_wave_results: {reason} -> {out_path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
