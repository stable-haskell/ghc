#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic Stackage L0..L3 receipt auto-ingestor (w257-15).

Consumes matrix receipt documents written by
``scripts/run_stackage_matrix.py`` (L0 shards, ``--merge-shards`` output,
or single-run ``--out`` files) and by the sharded offload drivers
``scripts/run_stackage_l1_driver.py`` / ``scripts/run_stackage_l2_l3_driver.py``
(which emit matrix-schema shard receipts), and merges the verified cells
additively into a Stackage summary JSON (e.g.
``docs/reports/stackage-matrix-runs.json``,
``docs/reports/stackage-matrix-l1.json``).

Every receipt passes the same fail-closed gates before anything is
written (exit 2, ``--out`` untouched):

* canonical identity: ``tool``/``schema``/``tool_version`` must equal the
  pinned ``run_stackage_matrix`` values (stale receipts refused);
* canonical variant keys: every ``variants`` entry and every cell
  ``variant`` must be a ``scripts/compiler_variants.py`` ``VARIANT_ORDER``
  key (unknown ``--variant`` typos refused, never silently ingested);
* canonical layers: every cell ``layer`` must be one of ``L0..L3`` (and,
  when ``--layer`` names one layer, every receipt and cell must carry
  exactly that layer);
* platform/host provenance: ``remote_host`` must normalize via
  ``normalize_remote_host`` and ``remote_arch`` must equal
  ``host_os_arch(remote_host)``; when ``--expected-host`` is given the
  receipt host must equal it, so a Darwin receipt can never land in a
  Linux summary (or vice versa);
* synthetic refusal: any hand-emitted synthetic-corpus fingerprint in
  the payload refuses the whole ingest (never ingested head-to-head);
* unverified-cell refusal: per-cell suite-stdout digest recomputation
  (tampered digests refused), seeded probe-kernel bytes must be present
  in the stdout of every executed ``PASS`` cell (a ``PASS`` without the
  seeded oracle bytes proves nothing), executed cells with no fresh
  suites must not claim a differential verdict, and the claimed
  ``diff_vs_stock`` must equal a locally recomputed
  ``annotate_diff_vs_stock`` verdict (fabricated ``MATCH`` refused).

Usage::

    python3 scripts/ingest_stackage_results.py \\
        --receipt /tmp/l1-shards/l1-shard-1of4.json \\
        --receipt '/tmp/l1-shards/l1-shard-*.json' \\
        --out docs/reports/stackage-matrix-l1.json
    python3 scripts/ingest_stackage_results.py --receipt shard.json \\
        --out /tmp/summary.json --layer L1 --expected-host x86_64-linux-9
    python3 scripts/ingest_stackage_results.py --receipt shard.json \\
        --out /tmp/summary.json --dry-run

``--dry-run`` runs every gate and reports the merged counts without
writing. An existing ``--out`` that is not a matrix document (no
``cells`` mapping) refuses instead of being clobbered.
"""

from __future__ import annotations

import argparse
import copy
import glob
import hashlib
import json
import sys
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parent
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

try:
    from scripts import run_stackage_matrix as matrix
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    import run_stackage_matrix as matrix  # type: ignore[no-redef]

try:
    from scripts.compiler_variants import VARIANT_ORDER  # noqa: F401
except ImportError:
    from compiler_variants import VARIANT_ORDER  # noqa: F401

try:
    from scripts.perf_dashboard import HAND_EMITTER_MARKERS as _MARKERS
except ImportError:
    try:
        from perf_dashboard import HAND_EMITTER_MARKERS as _MARKERS  # type: ignore[no-redef]  # noqa: F401
    except ImportError:
        _MARKERS = (
            "WasmGcLiveWasiEmitter",
            "LlvmPhaseBExpandedCorpus",
            "ClrLiveKernels",
            "LiveWasiEmitter",
            "LiveKernels",
            "ExpandedCorpus",
            "LiveBenchCorpus",
        )

SYNTHETIC_MARKERS: tuple[str, ...] = tuple(_MARKERS)

INGEST_TOOL = "ingest_stackage_results.py"
INGEST_VERSION = "1.0"

#: Differential verdicts an unverified cell may honestly carry: it never
#: executed a fresh suite, so it claims no comparison outcome.
UNVERIFIED_DIFF_OK = frozenset({"PENDING", "UNRUN", "ORACLE_FAIL"})


def payload_has_synthetic_markers(payload: object) -> list[str]:
    """Hand-emitter fingerprints present in *payload* (sorted)."""
    try:
        blob = json.dumps(payload, sort_keys=True, default=str)
    except (TypeError, ValueError):
        blob = str(payload)
    return sorted({m for m in SYNTHETIC_MARKERS if m in blob})


def fresh_suite_stdout_blob(cell: dict) -> str | None:
    """Joined stdout of fresh (non-legacy) executed suites, else ``None``."""
    suites = cell.get("suites")
    if not isinstance(suites, list):
        return None
    parts = [
        str(s.get("stdout", ""))
        for s in suites
        if isinstance(s, dict)
        and not s.get("legacy", False)
        and str(s.get("status", "")).upper() in ("PASS", "FAIL")
    ]
    if not parts:
        return None
    return "".join(parts)


def verify_cell_digest_fidelity(cells: dict) -> list[str]:
    """Per-cell suite-stdout hash fidelity; skips unexecuted cells."""
    problems: list[str] = []
    for key in sorted(cells):
        cell = cells[key]
        if not isinstance(cell, dict):
            problems.append("cell %r is not an object" % (key,))
            continue
        if cell.get("status") not in ("PASS", "FAIL"):
            continue  # unexecuted cells carry no digest obligation
        blob = fresh_suite_stdout_blob(cell)
        if blob is None:
            continue  # no fresh suites: nothing to verify
        want = hashlib.sha256(blob.encode()).hexdigest()
        got = cell.get("test_suite_stdout_sha256")
        if not isinstance(got, str) or got != want:
            problems.append(
                "suite-stdout digest mismatch for cell %r "
                "(package %r variant %r)"
                % (key, cell.get("package"), cell.get("variant"))
            )
    return problems


def check_receipt_identity(doc: object) -> list[str]:
    """Canonical tool/schema/version gate for one receipt doc."""
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["receipt is not a JSON object"]
    if doc.get("tool") != matrix.TOOL:
        problems.append(
            "foreign receipt tool %r, want %r"
            % (doc.get("tool"), matrix.TOOL)
        )
    if doc.get("schema") != matrix.SCHEMA:
        problems.append(
            "stale receipt schema %r, want %r"
            % (doc.get("schema"), matrix.SCHEMA)
        )
    if doc.get("tool_version") != matrix.TOOL_VERSION:
        problems.append(
            "stale receipt tool_version %r, want %r"
            % (doc.get("tool_version"), matrix.TOOL_VERSION)
        )
    variants = doc.get("variants")
    if not isinstance(variants, list) or not variants:
        problems.append("receipt has no variant list")
    else:
        for key in variants:
            if str(key) not in matrix._VARIANT_ORDER_SET:
                problems.append("foreign receipt variant %r" % (key,))
    cells = doc.get("cells")
    if not isinstance(cells, dict) or not cells:
        problems.append("receipt has no cells mapping")
    return problems


def check_receipt_provenance(
    doc: dict,
    *,
    expected_host: str | None = None,
    expected_layer: str | None = None,
) -> list[str]:
    """Platform/host/layer provenance gate for one receipt doc.

    Never raises on malformed input; every foreign or stale attribute
    is reported as a problem string (``[]`` means admissible).
    """
    problems: list[str] = []
    try:
        got_host = matrix.normalize_remote_host(doc.get("remote_host"))  # type: ignore[arg-type]
    except (ValueError, AssertionError, AttributeError, TypeError):
        got_host = "INVALID"
        problems.append(
            "foreign receipt host %r (not a supported campaign host)"
            % (doc.get("remote_host"),)
        )
    want_arch = matrix.host_os_arch(got_host if got_host != "INVALID" else None)
    if doc.get("remote_arch") != want_arch:
        problems.append(
            "foreign receipt arch %r, want %r for host %r"
            % (doc.get("remote_host"), want_arch, doc.get("remote_host"))
        )
    if expected_host is not None:
        try:
            want_host = matrix.normalize_remote_host(expected_host)
        except ValueError:
            problems.append("bad --expected-host %r" % (expected_host,))
            want_host = None
        if want_host is not None and got_host != want_host:
            problems.append(
                "foreign receipt host %r, want %r"
                % (doc.get("remote_host"), expected_host)
            )
    if expected_layer is not None:
        if doc.get("layer") is not None and doc.get("layer") != expected_layer:
            problems.append(
                "foreign receipt layer %r, want %r"
                % (doc.get("layer"), expected_layer)
            )
    return problems


def check_cell(
    key: str, cell: dict, doc_variants: list[str], expected_layer: str | None
) -> list[str]:
    """Canonical variant/layer/status/diff gate for one cell."""
    problems: list[str] = []
    variant = str(cell.get("variant"))
    if variant not in matrix._VARIANT_ORDER_SET:
        problems.append("foreign cell variant %r in cell %r" % (variant, key))
    elif variant not in {str(v) for v in doc_variants}:
        problems.append(
            "cell variant %r in cell %r not in receipt variant list"
            % (variant, key)
        )
    layer = str(cell.get("layer"))
    if layer not in matrix.STACKAGE_LAYERS:
        problems.append("non-canonical cell layer %r in cell %r" % (layer, key))
    elif expected_layer is not None and layer != expected_layer:
        problems.append(
            "foreign cell layer %r in cell %r, want %r"
            % (layer, key, expected_layer)
        )
    if cell.get("status") not in matrix.CELL_STATUSES:
        problems.append(
            "unknown cell status %r in cell %r"
            % (cell.get("status"), key)
        )
    if cell.get("diff_vs_stock") not in matrix.DIFF_VS_STOCK_VALUES:
        problems.append(
            "unknown diff_vs_stock %r in cell %r"
            % (cell.get("diff_vs_stock"), key)
        )
    return problems


def check_probe_bytes(cell: dict) -> list[str]:
    """Seeded probe-kernel gate for one executed ``PASS`` cell.

    A ``PASS`` whose fresh suites never printed the seeded oracle bytes
    proves nothing (synthetic or misattributed stdout); ``FAIL`` cells
    and cells without fresh suites carry no such obligation.
    """
    if cell.get("status") != "PASS":
        return []
    blob = fresh_suite_stdout_blob(cell)
    if blob is None:
        return []
    package = cell.get("package")
    version = cell.get("version")
    if not isinstance(package, str) or not isinstance(version, str):
        return ["PASS cell has no package/version for probe check"]
    _, expected = matrix.probe_kernel_source(package, version)
    if expected not in blob:
        return [
            "unverified PASS cell (package %r variant %r): seeded "
            "probe bytes absent from suite stdout" % (package, cell.get("variant"))
        ]
    return []


def check_diff_claims(cells: dict) -> list[str]:
    """Recomputed-differential gate over one receipt's cells.

    The claimed ``diff_vs_stock`` of every cell must equal a locally
    recomputed ``annotate_diff_vs_stock`` verdict; a fabricated ``MATCH``
    (or any unverified differential claim) refuses. Digest fidelity is
    verified first on the raw cells because the recomputation backfills
    missing digests (self-healing), which would otherwise hide tampering.
    """
    problems: list[str] = list(verify_cell_digest_fidelity(cells))
    if problems:
        return problems
    claimed = {
        key: (cell.get("diff_vs_stock") if isinstance(cell, dict) else None)
        for key, cell in cells.items()
    }
    for key, cell in cells.items():
        if not isinstance(cell, dict):
            problems.append("cell %r is not an object" % (key,))
            continue
        if cell.get("status") in ("PASS", "FAIL") and (
            fresh_suite_stdout_blob(cell) is None
            and cell.get("diff_vs_stock") not in UNVERIFIED_DIFF_OK
        ):
            problems.append(
                "unverified differential claim %r in cell %r "
                "(package %r variant %r): executed cell ran no fresh suites"
                % (
                    cell.get("diff_vs_stock"),
                    key,
                    cell.get("package"),
                    cell.get("variant"),
                )
            )
    if problems:
        return problems
    # Note [recompute on a copy]: ``annotate_diff_vs_stock`` mutates cells
    # in place (digest backfill, tally fields); the receipt itself must
    # stay byte-stable, so the recomputation runs on a deep copy and only
    # the ``diff_vs_stock`` verdicts are compared.
    shadow = copy.deepcopy(cells)
    matrix.annotate_diff_vs_stock(shadow)
    for key in sorted(cells):
        cell = cells[key]
        if not isinstance(cell, dict):
            continue
        want = shadow[key].get("diff_vs_stock")
        if claimed[key] != want:
            problems.append(
                "unverified differential claim %r in cell %r "
                "(package %r variant %r), recomputed %r"
                % (
                    claimed[key],
                    key,
                    cell.get("package"),
                    cell.get("variant"),
                    want,
                )
            )
    return problems


def check_receipt(
    doc: object,
    *,
    expected_host: str | None = None,
    expected_layer: str | None = None,
) -> list[str]:
    """Every fail-closed gate for one receipt doc (``[]`` = admissible)."""
    problems = check_receipt_identity(doc)
    if problems:
        return problems
    assert isinstance(doc, dict)
    markers = payload_has_synthetic_markers(doc)
    if markers:
        return [
            "synthetic-corpus fingerprints %s in receipt: hand-emitted "
            "kernels are never ingested; refusing ingest" % (markers,)
        ]
    problems.extend(
        check_receipt_provenance(
            doc, expected_host=expected_host, expected_layer=expected_layer
        )
    )
    cells = doc.get("cells")
    assert isinstance(cells, dict)
    doc_variants = doc.get("variants")
    assert isinstance(doc_variants, list)
    for key in sorted(cells):
        cell = cells[key]
        if not isinstance(cell, dict):
            problems.append("cell %r is not an object" % (key,))
            continue
        problems.extend(check_cell(key, cell, doc_variants, expected_layer))
        problems.extend(check_probe_bytes(cell))
    if problems:
        return problems
    problems.extend(check_diff_claims(cells))
    return problems


def verify_receipts(
    docs: list[dict],
    *,
    expected_host: str | None = None,
    expected_layer: str | None = None,
) -> tuple[dict, dict]:
    """Provenance-gated additive merge of verified receipt docs.

    Any foreign, stale, synthetic, or unverified receipt raises
    ``ValueError`` and nothing merges (fail closed).
    """
    if not docs:
        raise ValueError("no receipts to ingest")
    refused: list[str] = []
    for i, doc in enumerate(docs):
        for problem in check_receipt(
            doc, expected_host=expected_host, expected_layer=expected_layer
        ):
            refused.append("receipt #%d: %s" % (i, problem))
    if refused:
        raise ValueError(
            "refusing to ingest %d receipt problem(s): %s"
            % (len(refused), "; ".join(refused))
        )
    cells, summary = matrix.merge_shards(docs)
    # Post-merge digest fidelity: the merge recomputes suite-stdout hashes
    # from suite blobs (self-healing), so tampering is only visible
    # before the merge; re-verify the merged cells as well.
    digest_problems = verify_cell_digest_fidelity(cells)
    if digest_problems:
        raise ValueError(
            "refusing to ingest: merged digest fidelity failed: %s"
            % ("; ".join(digest_problems),)
        )
    return cells, summary


def build_summary_doc(
    cells: dict,
    summary: dict,
    *,
    receipts: list[str],
    expected_host: str | None,
    expected_layer: str | None,
) -> dict:
    """Deterministic summary document wrapping merged cells."""
    order = {k: i for i, k in enumerate(matrix.VARIANT_ORDER)}
    merged_variants = sorted(
        {str(c.get("variant")) for c in cells.values() if str(c.get("variant")) in order},
        key=lambda k: order[k],
    )
    host: str | None = None
    if expected_host is not None:
        host = matrix.normalize_remote_host(expected_host)
    return {
        "schema": matrix.SCHEMA,
        "tool": matrix.TOOL,
        "tool_version": matrix.TOOL_VERSION,
        "shard": "merged-ingest",
        "packages": sorted({k.split("\0")[0] for k in cells}),
        "variants": merged_variants,
        "cells": cells,
        "summary": summary,
        "remote_host": host,
        "remote_arch": matrix.host_os_arch(host),
        "ingest_provenance": {
            "tool": INGEST_TOOL,
            "tool_version": INGEST_VERSION,
            "receipts": sorted(receipts),
            "layer": expected_layer if expected_layer is not None else "all",
        },
    }


def ingest_into_summary(
    docs: list[dict],
    existing: dict | None,
    *,
    receipts: list[str],
    expected_host: str | None,
    expected_layer: str | None,
) -> dict:
    """Verify *docs* and merge them (additively) onto *existing*."""
    cells, _summary = verify_receipts(
        docs, expected_host=expected_host, expected_layer=expected_layer
    )
    if existing is not None:
        if not isinstance(existing, dict) or not isinstance(
            existing.get("cells"), dict
        ):
            raise ValueError("existing summary has no cells mapping")
        cells, _summary = matrix.merge_shards([existing, {"cells": cells}])
    _summary = {
        "cells_total": len(cells),
        "status_counts": {
            s: sum(1 for c in cells.values() if c.get("status") == s)
            for s in matrix.CELL_STATUSES
        },
        "conflicts_resolved": _summary.get("conflicts_resolved", 0),
    }
    return build_summary_doc(
        cells,
        _summary,
        receipts=receipts,
        expected_host=expected_host,
        expected_layer=expected_layer,
    )


def parse_layer(raw: str | None) -> str | None:
    """Parse ``--layer``; ``None``/``all`` means every canonical layer."""
    if raw is None or str(raw).strip().lower() == "all":
        return None
    name = str(raw).strip()
    if name not in matrix.STACKAGE_LAYERS:
        raise SystemExit(
            "error: bad --layer %r, want one of %s or all"
            % (raw, ", ".join(matrix.LAYER_ORDER))
        )
    return name


def expand_receipts(patterns: list[str]) -> list[str]:
    """Expand ``--receipt`` globs deterministically (fail closed)."""
    paths: list[str] = []
    for pattern in patterns:
        expanded = sorted(glob.glob(pattern))
        paths.extend(expanded if expanded else [pattern])
    seen = sorted(set(paths))
    if not seen:
        raise SystemExit("error: no --receipt given")
    return seen


def load_receipt(path: str) -> dict:
    """Load one receipt JSON file (fail closed on unreadable input)."""
    try:
        doc = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise SystemExit("error: cannot load receipt %s: %s" % (path, exc))
    if not isinstance(doc, dict):
        raise SystemExit("error: receipt %s is not a JSON object" % (path,))
    return doc


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        description="Fail-closed ingest of Stackage L0..L3 matrix receipts "
        "into a Stackage summary JSON."
    )
    ap.add_argument(
        "--receipt",
        action="append",
        default=[],
        help="receipt JSON path or glob (repeatable; matrix-schema docs "
        "from run_stackage_matrix.py / run_stackage_l1_driver.py / "
        "run_stackage_l2_l3_driver.py)",
    )
    ap.add_argument(
        "--out",
        required=True,
        help="summary JSON path to create or update additively",
    )
    ap.add_argument(
        "--layer",
        default="all",
        help="expected layer: L0, L1, L2, L3, or all (default: all)",
    )
    ap.add_argument(
        "--expected-host",
        default=None,
        help="expected campaign host (e.g. x86_64-linux-9); receipts from "
        "any other host are refused",
    )
    ap.add_argument(
        "--dry-run",
        action="store_true",
        help="run every gate and report merged counts without writing",
    )
    return ap


def main(argv: list[str] | None = None) -> int:
    ap = build_parser()
    args = ap.parse_args(argv)

    try:
        expected_layer = parse_layer(args.layer)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    if args.expected_host is not None:
        try:
            matrix.normalize_remote_host(args.expected_host)
        except ValueError as exc:
            print("error: %s" % (exc,), file=sys.stderr)
            return 2

    try:
        paths = expand_receipts(args.receipt)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    docs = [load_receipt(p) for p in paths]

    out = Path(args.out)
    existing: dict | None = None
    if out.is_file() and not args.dry_run:
        try:
            existing = json.loads(out.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            print(
                "error: existing --out %s is unreadable: %s; refusing to "
                "overwrite" % (out, exc),
                file=sys.stderr,
            )
            return 2
        if not isinstance(existing, dict):
            print(
                "error: existing --out %s is not a JSON object; refusing "
                "to overwrite" % (out,),
                file=sys.stderr,
            )
            return 2

    try:
        merged = ingest_into_summary(
            docs,
            existing,
            receipts=paths,
            expected_host=args.expected_host,
            expected_layer=expected_layer,
        )
    except ValueError as exc:
        print("ingest_stackage_results: %s" % (exc,), file=sys.stderr)
        return 2

    counts = merged["summary"]["status_counts"]
    cells_total = merged["summary"]["cells_total"]
    if args.dry_run:
        print(
            "dry-run: %d receipt(s) verified, %d cells "
            "(%s); no output written"
            % (
                len(docs),
                cells_total,
                ", ".join(
                    "%s=%d" % (k, counts.get(k, 0))
                    for k in matrix.CELL_STATUSES
                ),
            )
        )
        return 0
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(merged, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(
        "ingested %d receipt(s): %d cells "
        "(%s) -> %s"
        % (
            len(docs),
            cells_total,
            ", ".join("%s=%d" % (k, counts.get(k, 0)) for k in matrix.CELL_STATUSES),
            out,
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
