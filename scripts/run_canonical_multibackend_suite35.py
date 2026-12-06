#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Canonical .hs multibackend parity campaign, full 39-program suite (Track F).

Slot 9 (``mb-canon-suite35``) driver: matrices the complete canonical
suite -- the 29 ``benchmarks/suite/manifest.json`` families (tier1-4)
plus the 10 ``benchmarks/suite/tier5/layer1`` programs -- over the three
P1/Wave-1 targets ``clr``, ``llvm-pb`` and ``wasmgc``.

This driver is ADDITIVE: it reuses ``run_canonical_multibackend``
import-only (``run_cell``, ``cell_verdict``, ``receipt_provenance``,
``check_source_pairing`` provenance helpers) and never edits that
Slot 8-owned module. Differences from the Slot 8 campaign runner:

* cell coverage: tiers 1-4 via ``cmb.load_cells`` plus a dedicated
  ``tier5/layer1`` loader (``load_cells`` only globs one level deep
  and tier5 lives two levels down) plus one explicit honest-gap cell
  for ``tier4/compile-module-graph`` (a Python generator spec, no
  compilable ``.hs`` entry point);
* tier5 include plumbing: ``binary-protocol-codec``,
  ``self-codegen-corpus`` and ``text-utf8-pipeline`` import the
  sibling support module ``Tier5Util`` (``benchmarks/suite/tier5/``),
  which neither ``-i <harness>`` nor ``-i <source-dir>`` resolves.
  For tier5 cells the driver passes a per-cell staging harness dir
  containing symlinks to the real ``benchmarks/harness`` support
  sources plus ``Tier5Util.hs``. Only module *search paths* change;
  the compiled canonical ``Main.hs`` bytes (and their SHA-256) are
  identical on both legs, so INV-TEST-003/004 pairing is unaffected;
* receipt: same
  ``ghcjvm-canonical-multibackend-receipt-v1`` schema with a
  ``"campaign": "suite35"`` marker and the same Phase-3 verdict
  vocabulary. No timing-ratio columns are added by this driver
  (per-cell ``run_cell`` records keep their own fields verbatim).

INV-TEST-004 strictly applies: every cell compiles the EXACT SAME
canonical ``.hs`` bytes through ``.hs -> StgToMstg -> MstgOpt ->
Target`` (``clang`` for ``llvm-pb``, ``wasmtime``/``node`` worker
invocation for ``wasmgc``). Zero hand-emitted benchmark kernels: any
program whose source uses a feature a target refuses is recorded
honestly as ``unsupported-canonical-gap`` -- never substituted, never
paired across mismatched denominators.

Exit status: 0 once the receipt is written (tests assert on the
records, mirroring the Slot 8 runner contract); 2 on driver usage or
receipt-path errors.
"""

from __future__ import annotations

import argparse
import datetime
import json
import os
import re
import shutil
import sys
import tempfile
from pathlib import Path

DRIVER_DIR = Path(__file__).resolve().parent
if str(DRIVER_DIR) not in sys.path:
    sys.path.insert(0, str(DRIVER_DIR))

import run_canonical_multibackend as cmb

# Note [B3 Perf Runner Tooling]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# BATCH 134 linearizes the O(N^2) / repeated-scan hot paths in the perf
# runners without touching any INV-TEST-001..004 gate: guard predicates,
# SHA-256 same-source verification, the seeded canary, ratio/geomean
# formulas, CLI flags, and JSON schemas are byte-for-byte preserved.
# The pattern throughout is the same: build an indexed dict/set (or read
# a file) ONCE, then answer every per-cell / per-target query from the
# index in O(1). Hot regexes live precompiled at module level; no
# `re.compile` / `re.search` with a pattern string remains on any
# per-cell path.
_TIER5_UTIL_IMPORT_RE = re.compile(r"^import\s+Tier5Util\b", re.M)
_JSTG_IMPORT_RE = re.compile(r"^import\s+Jstg\.", re.M)

# Source bytes per canonical path, read ONCE per driver invocation: every
# (cell, target) leg previously re-read the same source file from disk.
_SUPPORT_NEEDS_CACHE: dict[str, tuple[bool, bool]] = {}

CAMPAIGN = "suite35"
TARGETS = ("clr", "llvm-pb", "wasmgc")

# Note [Tier5 loader parity]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~
# Tier5 cells ride the exact Slot 8 cell contract
# (``run_canonical_multibackend.load_cells``): a named variant reaches
# the executable as ``--variant=<v>`` via ``parameters`` (``default``
# cells pass nothing, preserving legacy argv), and ``bench.json``
# ``c_sources`` companions ride the cell into the native ``ghc -O2``
# command (``cmb.c_companion_sources``). The tier5 include plumbing
# stays separate (``cell_harness_dir`` stages ``Tier5Util``/``Jstg``
# beside the harness); only search paths change, never compiled bytes,
# so INV-TEST-003/004 pairing is unaffected.
#
# The 10 tier5/layer1 programs completing the 39 (manifest 29 + 10).
TIER5_LAYER1 = (
    "alex-happy-parsec-frontends",
    "binary-protocol-codec",
    "graph-shortest-path",
    "huffman-codec-roundtrip",
    "incremental-ast-transform",
    "lsm-sorted-run-merge",
    "mtl-service-pipeline",
    "self-codegen-corpus",
    "stm-orderbook-p99",
    "text-utf8-pipeline",
)

# Tier5 support module needed on the include path (sibling of layer1/).
TIER5_UTIL = "Tier5Util.hs"


def load_tier5_layer1_cells(suite_root: Path) -> list[dict]:
    """Load the tier5/layer1 canonical cells (source-driven).

    See Note [Tier5 loader parity]: the cell contract mirrors
    ``run_canonical_multibackend.load_cells`` (variant argv injection
    plus ``c_sources`` companions) so tier5 denominators ride the same
    native ``ghc -O2`` command shape as the Slot 8 tiers.
    """
    cells: list[dict] = []
    layer1 = suite_root / "tier5" / "layer1"
    if not layer1.is_dir():
        return cells
    for bench_json in sorted(layer1.glob("*/bench.json")):
        with open(bench_json, encoding="utf-8") as fh:
            spec = json.load(fh)
        bid = spec.get("id", bench_json.parent.name)
        source = bench_json.parent / spec.get("source", "Main.hs")
        if not source.is_file():
            continue
        # See Note [Tier5 loader parity]: companion list is data-driven
        # (``bench.json`` ``c_sources``, default ``[]``); sibling
        # ``*.c`` files are additionally auto-discovered by
        # ``cmb.c_companion_sources`` on the native leg, exactly like
        # the Slot 8 tiers.
        raw_c = spec.get("c_sources", [])
        c_sources = ([str(v) for v in raw_c]
                     if isinstance(raw_c, list) else [])
        for variant in spec.get("variants", ["default"]):
            entry_map = spec.get("target_entries", {})
            if not isinstance(entry_map, dict):
                entry_map = {}
            # See Note [Tier5 loader parity]: a named variant reaches
            # the executable as ``--variant=<v>`` (``default`` cells
            # pass nothing, preserving legacy argv). Without this, a
            # non-default tier5 cell (``parsec``, ``bellman-ford``,
            # ``heap-merge``, ``inline-let``) silently runs the default
            # code path and both variants measure the same denominator.
            params = dict(spec.get("parameters", {}))
            if variant != "default":
                params.setdefault("variant", variant)
            cells.append({
                "benchmark": bid,
                "variant": variant,
                "tier": "tier5",
                "source": str(source),
                "c_sources": list(c_sources),
                "parameters": params,
                "target_entries": {
                    str(k): str(v)
                    for k, v in entry_map.items()
                    if isinstance(k, str) and isinstance(v, str)
                },
            })
    return cells


def compile_module_graph_gap_cell(suite_root: Path) -> dict:
    """Explicit honest-gap cell for the non-Haskell generator spec.

    ``tier4/compile-module-graph`` is a manifest family whose entry
    point is ``generate_modules.py``: there is no canonical ``.hs``
    for the ``.hs -> StgToMstg -> MstgOpt -> Target`` pipeline to
    compile, so the driver records the refusal instead of attempting
    a meaningless compile (or silently dropping 1 of the 39).
    """
    return {
        "benchmark": "compile-module-graph",
        "variant": "default",
        "tier": "tier4",
        "source": str(suite_root / "tier4" / "compile-module-graph"
                      / "generate_modules.py"),
        "parameters": {},
        "target_entries": {},
        "suite35_gap_reason": (
            "non-Haskell generator spec (generate_modules.py): "
            "no canonical .hs entry point for the "
            ".hs -> StgToMstg -> MstgOpt -> Target pipeline"),
    }


def load_suite35_cells(suite_root: Path) -> list[dict]:
    """All 39 canonical programs as driver cells (tiers 1-5)."""
    cells = cmb.load_cells(suite_root, ["tier1", "tier2", "tier3", "tier4"])
    # ``load_cells`` keeps any existing entry-point file, including the
    # tier4 Python generator spec: only real Haskell sources ride the
    # compile pipeline here. The generator family is represented by
    # the explicit honest-gap cell below instead.

    cells = [c for c in cells if c["source"].endswith(".hs")]
    cells += load_tier5_layer1_cells(suite_root)
    cells.append(compile_module_graph_gap_cell(suite_root))
    return cells


def stage_support_harness(harness_dir: Path, work: Path, tag: str,
                          support_files: list[Path],
                          support_dirs: list[Path]) -> Path:
    """Stage a support-capable harness dir (symlinks, no copies).

    Links every entry of the real ``benchmarks/harness`` plus the
    given support files/dirs (sibling Haskell modules such as
    ``tier5/Tier5Util.hs`` or the ``Jstg/`` source tree) into one
    directory so a single ``-i`` resolves both ``BenchmarkHarness``
    and the support modules on the native and target legs. Symlink
    targets are absolute (a relative target would dangle: it resolves
    against the link's directory, not the driver's cwd), and the
    linked bytes stay identical to the canonical files, so the
    SHA-256 same-source rule is unaffected -- only module *search
    paths* change, never compiled bytes.
    """
    staged = work / f"suite35-{tag}-harness"
    if staged.is_dir():
        return staged
    staged.mkdir(parents=True, exist_ok=True)
    for entry in sorted(harness_dir.iterdir()):
        link = staged / entry.name
        if not link.exists():
            link.symlink_to(entry.resolve())
    for support in support_files:
        link = staged / support.name
        if support.is_file() and not link.exists():
            link.symlink_to(support.resolve())
    for support in support_dirs:
        link = staged / support.name
        if support.is_dir() and not os.path.lexists(link):
            link.symlink_to(support.resolve())
    return staged


def stage_tier5_harness(harness_dir: Path, tier5_dir: Path,
                        work: Path) -> Path:
    """Stage a tier5-capable harness dir (see ``stage_support_harness``)."""
    return stage_support_harness(
        harness_dir, work, "tier5", [tier5_dir / TIER5_UTIL], [])


def stage_jstg_harness(harness_dir: Path, root: Path, work: Path) -> Path:
    """Stage a ``Jstg.*``-capable harness dir for tier4 cells."""
    return stage_support_harness(
        harness_dir, work, "jstg", [], [root / "native-hs" / "jstg" / "Jstg"])


def cell_support_needs(cell: dict) -> tuple[bool, bool]:
    """Whether a cell's source imports sibling support modules.

    Data-driven (never a benchmark-name list): any canonical program
    importing ``Tier5Util`` or ``Jstg.*`` needs its source tree on the
    include path of both legs.
    """
    source = str(cell.get("source", ""))
    cached = _SUPPORT_NEEDS_CACHE.get(source)
    if cached is not None:
        return cached
    try:
        text = Path(cell["source"]).read_text(encoding="utf-8")
    except OSError:
        return (False, False)
    result = (
        _TIER5_UTIL_IMPORT_RE.search(text) is not None,
        _JSTG_IMPORT_RE.search(text) is not None,
    )
    _SUPPORT_NEEDS_CACHE[source] = result
    return result


def cell_harness_dir(cell: dict, harness_dir: Path, suite_root: Path,
                     work: Path) -> Path:
    """Per-cell harness dir (support modules ride a staged include dir).

    Cells whose source imports ``Tier5Util`` and/or ``Jstg.*`` get a
    staged dir linking the harness plus those source trees. All other
    cells use the harness dir verbatim (identical to the Slot 8
    runner).
    """
    root = suite_root.parent.parent
    want_util, want_jstg = cell_support_needs(cell)
    if not want_util and not want_jstg:
        return harness_dir
    tag = "support-" + ("util" if want_util else "") + (
        "-jstg" if want_jstg else "")
    files = [suite_root / "tier5" / TIER5_UTIL] if want_util else []
    dirs = [root / "native-hs" / "jstg" / "Jstg"] if want_jstg else []
    return stage_support_harness(harness_dir, work, tag.strip("-"), files,
                                 dirs)


def run_suite35_cell(cell: dict, target: str, args: argparse.Namespace,
                     harness_dir: Path, suite_root: Path,
                     work: Path) -> dict:
    """Run one suite35 cell, short-circuiting non-Haskell gap cells."""
    reason = cell.get("suite35_gap_reason")
    if reason is not None:
        try:
            src_hash: str | None = cmb.sha256_file(Path(cell["source"]))
        except OSError:
            src_hash = None
        return {
            "benchmark": cell["benchmark"],
            "variant": cell["variant"],
            "tier": cell["tier"],
            "target": target,
            "source": str(cell["source"]),
            "status": cmb.STATUS_GAP,
            "verdict": cmb.VERDICT_UNSUPPORTED,
            "note": f"CANONICAL_COMPILE_UNSUPPORTED stage=suite35: {reason}",
            "source_sha256": src_hash,
        }
    harness = cell_harness_dir(cell, harness_dir, suite_root, work)
    return cmb.run_cell(cell, target, args, harness, suite_root, work)


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        description="Canonical .hs suite35 multibackend campaign (Track F).")
    ap.add_argument("--suite", default="benchmarks/suite")
    ap.add_argument("--harness-dir", default="benchmarks/harness")
    ap.add_argument("--compiler", required=True,
                    help="canonical-multibackend-compile binary")
    ap.add_argument("--ghc", default="ghc")
    ap.add_argument("--wasmtime", default="wasmtime")
    ap.add_argument("--node", default="node",
                    help="node fallback executor for wasmgc worker-entry "
                         "invocation (import-free modules only)")
    ap.add_argument("--clang", default="clang")
    ap.add_argument("--dotnet", default="dotnet",
                    help="dotnet executor for clr target legs")
    ap.add_argument("--out", required=True, help="NEW receipt JSON path")
    ap.add_argument("--benchmarks", default="",
                    help="comma-separated benchmark id subset "
                         "(default: all 39 programs)")
    ap.add_argument("--targets", default=",".join(TARGETS))
    ap.add_argument("--iterations", type=int, default=3)
    ap.add_argument("--warmup", type=int, default=1)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--timeout", type=int, default=600,
                    help="per-command timeout seconds")
    ap.add_argument("--keep-work", action="store_true")
    ap.add_argument("--libdir", default=None,
                    help="explicit GHC libdir for the in-tree pipeline "
                         "(default: omit --libdir so the compiler binary "
                         "uses its own pinned matching GHC libdir)")
    return ap


def main(argv: list[str] | None = None) -> int:
    ap = build_parser()
    args = ap.parse_args(argv)

    suite_root = Path(args.suite)
    harness_dir = Path(args.harness_dir)
    out_path = Path(args.out)
    forbidden = ("perf-history.json",)
    if out_path.name in forbidden or out_path.name.endswith("-summary.json"):
        print(f"refusing to write protected file: {out_path}", file=sys.stderr)
        return 2
    targets = [t for t in args.targets.split(",") if t]
    for t in targets:
        if t not in TARGETS:
            print(f"unknown target: {t} (want {','.join(TARGETS)})",
                  file=sys.stderr)
            return 2

    cells = load_suite35_cells(suite_root)
    wanted = {b for b in args.benchmarks.split(",") if b}
    if wanted:
        cells = [c for c in cells if c["benchmark"] in wanted]
    if not cells:
        print("no suite35 cells selected", file=sys.stderr)
        return 2
    programs = sorted({c["benchmark"] for c in cells})
    print(f"suite35: {len(programs)} programs, {len(cells)} cells x "
          f"{targets}", file=sys.stderr)

    # NOTE: no libdir derivation here. Leaving args.libdir None omits
    # --libdir so the compiler binary uses its own pinned matching GHC
    # libdir (INV-COMP-001). Deriving one from PATH `ghc` risks a GHC
    # library/settings skew ("No entry for ..." at session init) when
    # that `ghc` is not the pinned compiler that built the binary.

    work = Path(tempfile.mkdtemp(prefix="canonical-multibackend-suite35-"))
    results: list[dict] = []
    try:
        for cell in cells:
            for target in targets:
                results.append(run_suite35_cell(
                    cell, target, args, harness_dir, suite_root, work))
    finally:
        if not args.keep_work:
            shutil.rmtree(work, ignore_errors=True)

    # B3: single pass over results (was: seven full scans — four status
    # counts plus one `cell_verdict` scan per verdict bucket). Tallies
    # are identical; `cell_verdict` is evaluated once per record.
    paired = 0
    gaps = 0
    wasm_ok = 0
    runtime_missing = 0
    verdict_tallies = {
        cmb.VERDICT_OK: 0,
        cmb.VERDICT_UNSUPPORTED: 0,
        cmb.VERDICT_COMPILE_ERROR: 0,
    }
    for record in results:
        status = record["status"]
        if status == cmb.STATUS_PAIRED:
            paired += 1
        if status == cmb.STATUS_GAP:
            gaps += 1
        if status == cmb.STATUS_WASM_INVOKE_OK:
            wasm_ok += 1
        if status == cmb.STATUS_RUNTIME_UNAVAILABLE:
            runtime_missing += 1
        verdict = cmb.cell_verdict(record.get("status"))
        if verdict in verdict_tallies:
            verdict_tallies[verdict] += 1
    verdict_counts = dict(verdict_tallies)
    provenance = cmb.receipt_provenance(results)
    receipt = {
        "schema": "ghcjvm-canonical-multibackend-receipt-v1",
        "campaign": CAMPAIGN,
        "timestamp": datetime.datetime.now(
            datetime.timezone.utc).isoformat(),
        "host": os.uname().nodename if hasattr(os, "uname") else "unknown",
        "toolchain": {
            "ghc": cmb.tool_version([args.ghc, "--version"], args.timeout),
            "wasmtime": cmb.tool_version([args.wasmtime, "--version"],
                                         args.timeout),
            "node": cmb.tool_version([args.node, "--version"], args.timeout),
            "clang": cmb.tool_version([args.clang, "--version"], args.timeout),
            "dotnet": cmb.tool_version([args.dotnet, "--version"], args.timeout),
        },
        "invocation": {
            "benchmarks": (sorted(wanted) if wanted
                           else f"all-{len(programs)}"),
            "targets": targets,
            "iterations": args.iterations,
            "warmup": args.warmup,
            "seed": args.seed,
        },
        "counts": {
            "programs": len(programs),
            "cells": len(results),
            "paired": paired,
            "unsupported_canonical_gap": gaps,
            "wasm_invoke_ok": wasm_ok,
            "runtime_unavailable": runtime_missing,
            "verdict_counts": verdict_counts,
        },
        "provenance": provenance,
        "note": ("Suite35: every paired cell compiled the EXACT SAME "
                 "canonical .hs for both sides and asserted byte-identical "
                 "stdout. Gap cells name the refusing stage; no mini-kernel "
                 "was substituted and no mismatched denominator was paired."),
        "cells": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(receipt, indent=2) + "\n",
                        encoding="utf-8")
    print(f"cells={len(results)} paired={paired} "
          f"unsupported-canonical-gap={gaps} "
          f"wasm-invoke-ok={wasm_ok} "
          f"runtime-unavailable={runtime_missing} -> {out_path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())

