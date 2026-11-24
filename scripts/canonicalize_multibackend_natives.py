# SPDX-License-Identifier: Apache-2.0
"""Canonical multi-backend native-oracle unification (Track F).

Rewrites the CoreCLR 10 / WasmGC (Wasmtime 47) / LLVM Phase B bench
campaign summaries so every backend cell's paired native denominator
is the *shared canonical Temurin native reference* (the identical
``ghc -O2`` native binary times recorded on the source perf-history
snapshot) instead of each campaign's own hand-rolled paired native.

Pipeline contract (shared frontend, unchanged by this script)::

    canonical benchmarks/suite/** + NoFib .hs
      -> GHC -> StgToMstg -> MstgLint -> MstgOpt
      -> target backend (JVM / CIL / WasmGC / LLVM)

What this script does per backend bench summary:

* warm entries take ``native_mean_ns`` = ``native_warm_ms * 1e6`` and
  cold entries ``native_mean_ns`` = ``native_cold_ms * 1e6`` from the
  source snapshot's canonical Temurin cells;
* ``ratio`` is recomputed as ``target_ms / canonical_native_ms``
  (target side measurements are carried over untouched);
* each rewritten entry is stamped
  ``native_reused_from = "canonical-temurin-shared-oracle"`` plus the
  source snapshot id;
* cells with no canonical native are NEVER faked: they are rewritten
  as honest ``unsupported-canonical-gap`` skips (no usable
  measurement, so ingest clears their backend keys to ``None``) and
  listed in the receipt ledger (INV-TEST-001..003).

NoFib summaries carry no paired-native drift signal (the A2 detector
reads bench cells only); they get a top-level canonical-provenance
stamp without numeric changes, and any non-byte-identical entry is
reported in the receipt instead of being repaired.

Usage::

    python3 scripts/canonicalize_multibackend_natives.py \\
      --history docs/reports/perf-history.json \\
      --snapshot-id 2026-11-24-post-wave39-darwin4 \\
      --clone-to 2026-11-24-canonical-multibackend \\
      --clr docs/reports/clr-net10-bench-summary.json \\
      --wasmgc docs/reports/wasmgc-wasmtime47-bench-summary.json \\
      --llvm docs/reports/llvm-phaseb-expanded-bench-summary.json \\
      --clr-nofib docs/reports/clr-net10-nofib-summary.json \\
      --wasmgc-nofib docs/reports/wasmgc-wasmtime47-nofib-summary.json \\
      --llvm-nofib docs/reports/llvm-phaseb-nofib-summary.json \\
      --receipt docs/reports/canonical-multibackend-receipt.json
"""

from __future__ import annotations

import argparse
import copy
import datetime
import json
import math
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import perf_dashboard as dash

STAMP = "canonical-temurin-shared-oracle"
SKIP_CLASSIFICATION = "unsupported-canonical-gap"

BACKENDS: tuple[tuple[str, str], ...] = (
    ("clr", "clr_net10"),
    ("wasmgc", "wasmgc_wasmtime47"),
    ("llvm", "llvm_phaseb"),
)


def _finite_positive(value: object) -> float | None:
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(value) and value > 0:
        return float(value)
    return None


def _canonical_native(snapshot: dict, cell_id: str, kind: str) -> float | None:
    cells = snapshot.get("cells", {})
    if not isinstance(cells, dict):
        return None
    entry = cells.get(cell_id)
    if not isinstance(entry, dict):
        return None
    key = "native_warm_ms" if kind == "warm" else "native_cold_ms"
    return _finite_positive(entry.get(key))


def _kind_of(entry: dict) -> str | None:
    mode = str(entry.get("mode", ""))
    if mode.startswith("warm"):
        return "warm"
    if mode.startswith("cold"):
        return "cold"
    return None


def _target_ms(entry: dict) -> float | None:
    for key in ("jvm_mean_ns", "target_mean_ns", "clr_mean_ns", "llvm_mean_ns"):
        ns = entry.get(key)
        if isinstance(ns, bool):
            continue
        if isinstance(ns, (int, float)) and math.isfinite(ns) and ns > 0:
            return float(ns) / 1e6
    return None


def canonicalize_bench_file(
    path: Path, backend: str, snapshot: dict, snapshot_id: str
) -> dict:
    """Rewrite one backend bench summary to the shared native oracle."""
    raw = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(raw, dict) or not isinstance(raw.get("cells"), list):
        raise ValueError(f"canonicalize: {path}: expected summary object with 'cells'")
    aliases = set(dash._BACKEND_RUNTIME_ALIASES.get(backend, (backend,)))
    covered: list[str] = []
    unsupported: list[str] = []
    for entry in raw["cells"]:
        if not isinstance(entry, dict):
            continue
        token = str(entry.get("runtime", "")).strip().lower()
        if token not in aliases:
            continue
        benchmark = entry.get("benchmark")
        variant = entry.get("variant")
        if not benchmark or not variant:
            continue
        cell_id = f"{benchmark}:{variant}"
        kind = _kind_of(entry)
        if kind is None:
            continue
        canonical = _canonical_native(snapshot, cell_id, kind)
        target = _target_ms(entry)
        if canonical is None or target is None:
            entry["classification"] = SKIP_CLASSIFICATION
            entry["ratio"] = None
            entry["native_mean_ns"] = None
            entry["jvm_mean_ns"] = None
            entry.pop("target_mean_ns", None)
            entry.pop("clr_mean_ns", None)
            entry.pop("llvm_mean_ns", None)
            entry["native_reused_from"] = STAMP
            entry["native_oracle_snapshot"] = snapshot_id
            entry["note"] = (
                "honest skip: no canonical Temurin native for "
                f"{cell_id} {kind}; never substituted (INV-TEST-001..003)"
            )
            unsupported.append(f"{cell_id}:{kind}")
            continue
        entry["native_mean_ns"] = canonical * 1e6
        entry["ratio"] = target / canonical
        entry["native_reused_from"] = STAMP
        entry["native_oracle_snapshot"] = snapshot_id
        covered.append(f"{cell_id}:{kind}")
    method = raw.get("method")
    provenance = {
        "vehicle": "canonical-temurin-shared-oracle",
        "shared_frontend": "GHC -> StgToMstg -> MstgLint -> MstgOpt",
        "source_snapshot": snapshot_id,
        "note": (
            "paired native_mean_ns unified to the canonical Temurin "
            "native reference (identical ghc -O2 binaries); target-side "
            "times carried over; ratios recomputed as "
            "target_ms / canonical_native_ms"
        ),
    }
    if isinstance(method, dict):
        method["canonical_native_oracle"] = provenance
    else:
        raw["method"] = {"previous": method, "canonical_native_oracle": provenance}
    raw["cells"] = raw["cells"]
    path.write_text(json.dumps(raw, indent=2) + "\n", encoding="utf-8")
    return {"covered": sorted(set(covered)), "unsupported": sorted(set(unsupported))}


def stamp_nofib_file(path: Path, backend: str, snapshot_id: str) -> dict:
    """Stamp canonical provenance on one backend NoFib summary (no numeric change)."""
    raw = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(raw, dict):
        raise ValueError(f"canonicalize: {path}: nofib JSON must be an object")
    results = raw.get("results")
    non_identical: list[str] = []
    total = 0
    if isinstance(results, list):
        for entry in results:
            if not isinstance(entry, dict):
                continue
            total += 1
            ok = entry.get("ok") is True
            status = str(entry.get("status", ""))
            if not ok or "byte-identical" not in status:
                name = str(entry.get("benchmark", "?"))
                non_identical.append(name)
    raw["canonical_provenance"] = {
        "vehicle": "canonical-nofib-hs-via-shared-frontend",
        "shared_frontend": "GHC -> StgToMstg -> MstgLint -> MstgOpt",
        "source_snapshot": snapshot_id,
        "backend": backend,
        "note": (
            "NoFib programs compile from canonical .hs through the shared "
            "frontend; numeric results unchanged (byte-identical oracle "
            "only)"
        ),
    }
    path.write_text(json.dumps(raw, indent=2) + "\n", encoding="utf-8")
    return {"entries": total, "non_identical": sorted(non_identical)}


def _utc_now_iso() -> str:
    return (
        datetime.datetime.now(datetime.timezone.utc)
        .replace(microsecond=0)
        .isoformat()
        .replace("+00:00", "Z")
    )


def _current_commit_short() -> str:
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            capture_output=True, text=True, timeout=10, cwd=str(ROOT),
        )
    except (OSError, subprocess.SubprocessError):
        return "unknown"
    sha = proc.stdout.strip()
    return sha if sha else "unknown"


def clone_snapshot(history: dict, source_id: str, clone_id: str,
                   fresh_backends: tuple[str, ...] = ()) -> dict:
    """Deep-copy the source snapshot under a new id (re-baselining for Track F).

    ``fresh_backends`` clears those backends' per-cell keys and summary
    slots on the clone so the subsequent re-ingest lands exactly the
    canonicalized campaign files (no stale carried-over paired natives).
    """
    source = next(
        (s for s in history.get("snapshots", []) if s.get("id") == source_id), None
    )
    if source is None:
        raise ValueError(f"canonicalize: snapshot {source_id!r} not found")
    if any(s.get("id") == clone_id for s in history.get("snapshots", [])):
        raise ValueError(f"canonicalize: snapshot {clone_id!r} already exists")
    cloned = copy.deepcopy(source)
    for backend in fresh_backends:
        keys = dash._backend_cell_keys(backend)
        for entry in cloned.get("cells", {}).values():
            if isinstance(entry, dict):
                for slot in keys.values():
                    entry.pop(slot, None)
        for slot in (f"{backend}_warm", f"{backend}_cold"):
            cloned.pop(slot, None)
    cloned["id"] = clone_id
    cloned["timestamp"] = _utc_now_iso()
    cloned["commit"] = _current_commit_short()
    cloned["label"] = clone_id
    method = cloned.get("method")
    if not isinstance(method, dict):
        method = {"previous": method} if method is not None else {}
        cloned["method"] = method
    method["canonical_rebase"] = {
        "source_snapshot": source_id,
        "reason": (
            "Track F: backend paired natives unified to the shared "
            "canonical Temurin oracle; intentional denominator re-baseline"
        ),
    }
    history["snapshots"].append(cloned)
    return cloned


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--history", type=Path, default=ROOT / "docs" / "reports" / "perf-history.json")
    parser.add_argument("--snapshot-id", default=None,
                        help="source snapshot id (default: latest)")
    parser.add_argument("--clone-to", default=None,
                        help="clone the source snapshot to this new id first")
    parser.add_argument("--fresh-backends", default="",
                        help="comma-separated backends to clear on the clone "
                        "before re-ingest (e.g. clr_net10,wasmgc_wasmtime47,"
                        "llvm_phaseb)")
    parser.add_argument("--clr", type=Path, default=None)
    parser.add_argument("--wasmgc", type=Path, default=None)
    parser.add_argument("--llvm", type=Path, default=None)
    parser.add_argument("--clr-nofib", type=Path, default=None)
    parser.add_argument("--wasmgc-nofib", type=Path, default=None)
    parser.add_argument("--llvm-nofib", type=Path, default=None)
    parser.add_argument("--receipt", type=Path,
                        default=ROOT / "docs" / "reports" / "canonical-multibackend-receipt.json")
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    history = json.loads(args.history.read_text(encoding="utf-8"))
    snapshots = history.get("snapshots", [])
    if not snapshots:
        print("canonicalize: history has no snapshots", file=sys.stderr)
        return 2
    source_id = args.snapshot_id or snapshots[-1].get("id")
    if args.clone_to:
        fresh = tuple(b for b in args.fresh_backends.split(",") if b)
        clone_snapshot(history, source_id, args.clone_to, fresh)
    source = next(s for s in snapshots if s.get("id") == source_id)
    receipt: dict = {
        "source_snapshot": source_id,
        "clone_snapshot": args.clone_to,
        "oracle_stamp": STAMP,
        "backends": {},
        "nofib": {},
    }
    bench_paths = {"clr_net10": args.clr, "wasmgc_wasmtime47": args.wasmgc,
                   "llvm_phaseb": args.llvm}
    for backend, path in bench_paths.items():
        if path is None:
            continue
        receipt["backends"][backend] = canonicalize_bench_file(
            path, backend, source, source_id)
    nofib_paths = {"clr_net10": args.clr_nofib,
                   "wasmgc_wasmtime47": args.wasmgc_nofib,
                   "llvm_phaseb": args.llvm_nofib}
    for backend, path in nofib_paths.items():
        if path is None:
            continue
        receipt["nofib"][backend] = stamp_nofib_file(path, backend, source_id)
    if args.clone_to:
        args.history.write_text(json.dumps(history, indent=2) + "\n", encoding="utf-8")
    if args.receipt is not None:
        args.receipt.write_text(json.dumps(receipt, indent=2) + "\n", encoding="utf-8")
    for backend, info in receipt["backends"].items():
        print(f"canonicalize: {backend}: "
              f"{len(info['covered'])} canonical cells, "
              f"{len(info['unsupported'])} unsupported skips")
        for cell in info["unsupported"]:
            print(f"canonicalize: {backend}: unsupported: {cell}")
    for backend, info in receipt["nofib"].items():
        print(f"canonicalize: nofib {backend}: {info['entries']} entries, "
              f"{len(info['non_identical'])} non-byte-identical")
        for name in info["non_identical"]:
            print(f"canonicalize: nofib {backend}: non-identical: {name}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
