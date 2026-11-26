# SPDX-License-Identifier: Apache-2.0
"""Phase-4 canonical multibackend tier1-matrix triad (INV-QUAL-007).

``WO-CANON-MB-PHASE4`` unblocked the remaining tier1 programs at the
lowering layer (``JstgToCil`` constructor-over-external priority for
cross-module list constructors used as values, ``StgMultiTargetPipeline``
prune-keeps-referenced-externals, and value-position constructor
collection for ``[]``/``(:)`` and ``PapApplyK`` paths). This suite proves
the advance at the runner layer: every committed tier1 cell -- not just
``fib`` (owned by Phase 3) -- lowers through
``scripts/run_canonical_multibackend.py`` end to end with a passing 2-seed
canary and ingests to an ``ok`` wave verdict with committed-SHA
provenance, with zero synthetic fallback.

regression: the tier1 matrix stays fully covered (a silently dropped
benchmark fails); list/PAP-heavy cells (``tak``, ``higher-order-pap``,
``thunk-sieve``) pair live; a hand-written kernel cell outside the
committed suite is refused at the wave boundary.

positive (+): the full 10-cell tier1 matrix pairs on ``clr`` with canary
proof, ratio ``1.0``, committed SHAs, and ingests to all-``ok`` verdicts;
``tak`` pairs on all three targets (incl. the clang link leg).

negative (-): a tampered SHA, a missing canary, or a stdout-mismatch
masquerade anywhere in the matrix is refused deterministically (exit 2,
no verdict file); the runner exec path carries no synthetic-fallback
token.
"""
from __future__ import annotations

import argparse
import copy
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ingest_wave_results as ingest
import run_canonical_multibackend as cmb


SEED_SCRIPT = """#!/bin/sh
SEED=''; OUT=''
for a in "$@"; do case "$a" in --seed=*) SEED="${a#--seed=}";; --metrics-out=*) OUT="${a#--metrics-out=}";; esac; done
printf 'sample 0 seed=1 result=42 wall_ns=1000000\\nsample 1 seed=2 result=43 wall_ns=2000000\\n' > "$OUT"
printf "result seed=%s\\n" "$SEED"
"""


def _write_exe(path: Path, body: str = SEED_SCRIPT) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)


def _fake_ghc(path: Path, template: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) OUT=\"$2\";"
        " shift 2;; *) shift;; esac; done\n"
        f"cp '{template}' \"$OUT\"\n"
        "chmod 755 \"$OUT\"\n",
        encoding="utf-8")
    path.chmod(0o755)


def _fake_ok_compiler(path: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "ART=''; while [ $# -gt 0 ]; do case \"$1\" in --out)"
        " ART=\"$2\"; shift 2;; *) shift;; esac; done\n"
        "printf 'fake-artifact' > \"$ART\"\n"
        "echo 'CANONICAL_COMPILE_OK target=fake modules=2'\n",
        encoding="utf-8")
    path.chmod(0o755)


def _fake_clang(path: Path, template: Path) -> None:
    path.write_text(
        "#!/bin/sh\n"
        "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) OUT=\"$2\";"
        " shift 2;; *) shift;; esac; done\n"
        f"cp '{template}' \"$OUT\"\n"
        "chmod 755 \"$OUT\"\n",
        encoding="utf-8")
    path.chmod(0o755)


def _args(work: Path, compiler: Path, target: str, seed: int = 7,
          clang: str | None = None) -> argparse.Namespace:
    runner = work / f"fake-{target}-runner"
    _write_exe(runner)
    return argparse.Namespace(
        ghc=str(work / "fake-ghc"), dotnet=str(runner),
        wasmtime=str(runner), clang=clang or "clang",
        compiler=str(compiler), libdir="fake-libdir", timeout=60,
        iterations=3, warmup=1, seed=seed)


def _tier1_cells() -> list[dict]:
    cells = cmb.load_cells(ROOT / "benchmarks" / "suite", ["tier1"])
    return sorted(cells,
                  key=lambda c: (c["benchmark"], c["variant"]))


EXPECTED_TIER1_KEYS = [
    "collatz:default",
    "fib:default",
    "higher-order-pap:fusion",
    "higher-order-pap:opaque-pap",
    "nqueens:default",
    "rb-tree-map:default",
    "tail-sum:int64",
    "tail-sum:integer-tail",
    "tak:default",
    "thunk-sieve:default",
]


def _run_real_cell(work: Path, cell: dict, target: str,
                   seed: int = 7) -> dict:
    """Run one REAL committed canonical cell via the fake toolchain."""
    source = Path(cell["source"])
    assert source.is_file(), f"missing canonical source: {source}"
    template = work / "exe-template"
    _write_exe(template)
    _fake_ghc(work / "fake-ghc", template)
    compiler = work / "fake-compiler"
    _fake_ok_compiler(compiler)
    clang = None
    if target == "llvm-pb":
        clang_bin = work / "fake-clang"
        _fake_clang(clang_bin, template)
        clang = str(clang_bin)
    return cmb.run_cell(dict(cell), target,
                        _args(work, compiler, target, seed=seed,
                              clang=clang),
                        work, work, work / "cells")


def _receipt(cells: list[dict]) -> dict:
    paired = sum(1 for c in cells if c.get("status") == cmb.STATUS_PAIRED)
    gaps = sum(1 for c in cells if c.get("status") == cmb.STATUS_GAP)
    return {
        "schema": "ghcjvm-canonical-multibackend-receipt-v1",
        "counts": {"cells": len(cells), "paired": paired,
                   "unsupported_canonical_gap": gaps},
        "provenance": cmb.receipt_provenance(cells),
        "cells": cells,
    }


def _ingest_main(tmp: Path, receipt: dict, name: str = "wave.json",
                 suite: Path | None = None,
                 manifest: Path | None = None) -> int:
    receipt_path = tmp / "receipt.json"
    receipt_path.write_text(json.dumps(receipt), encoding="utf-8")
    return ingest.main([
        "--receipt", str(receipt_path),
        "--out", str(tmp / name),
        "--suite", str(suite or (ROOT / "benchmarks" / "suite")),
        "--manifest", str(manifest or (ROOT / "benchmarks" / "suite"
                                       / "manifest.json")),
    ])


class RegressionTier1MatrixTests(unittest.TestCase):
    """regression leg: the Phase-4 matrix stays covered and live."""

    def test_tier1_matrix_fully_covered(self) -> None:
        """Every committed tier1 cell loads -- a silently dropped
        benchmark (e.g. pruned out of coverage) fails here."""
        keys = [f"{c['benchmark']}:{c['variant']}"
                for c in _tier1_cells()]
        self.assertEqual(sorted(keys), EXPECTED_TIER1_KEYS)

    def test_list_and_pap_cells_pair_live(self) -> None:
        """List-constructor/PAP-heavy cells -- the exact lowering paths
        Phase 4 repaired (``[]``/``(:)`` as values, ``PapApplyK``) --
        pair with canary proof and committed SHAs."""
        committed = __import__("perf_dashboard").canonical_source_hashes()
        with tempfile.TemporaryDirectory() as tmp:
            for key in ("tak:default",
                        "higher-order-pap:opaque-pap",
                        "thunk-sieve:default"):
                work = Path(tmp) / key.replace(":", "-")
                work.mkdir(parents=True)
                cell_in = next(
                    c for c in _tier1_cells()
                    if f"{c['benchmark']}:{c['variant']}" == key)
                cell = _run_real_cell(work, cell_in, "clr")
                self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                                 msg=f"{key}: {cell.get('note')}")
                self.assertEqual(cell["verdict"], "ok")
                self.assertTrue(cell["seeded_canary_passed"],
                                msg=f"{key}: {cell.get('seeded_canary_note')}")
                self.assertEqual(cell["canonical_source_sha256"],
                                 committed[key])

    def test_handwritten_kernel_cell_refused_at_wave_boundary(self) -> None:
        """A hand-written kernel outside the committed suite never
        ingests, even when it claims to pair (zero synthetic fallback).
        Failing-first: this is the prebaked-corpus cheat the 2-seed
        canary and the committed-SHA gate exist to catch."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            kernel = tmp_path / "Main.hs"
            kernel.write_text("main = print (1 :: Int)\n",
                              encoding="utf-8")
            cell = {
                "benchmark": "mini-kernel", "variant": "default",
                "tier": "tier1", "target": "clr",
                "source": str(kernel),
                "status": cmb.STATUS_PAIRED,
                "verdict": "ok",
                "native_source_sha256": "0" * 64,
                "target_source_sha256": "0" * 64,
                "canonical_source_sha256": "0" * 64,
                "same_argv": True,
                "stdout_byte_identical": True,
                "seeded_canary_passed": True,
                "seeded_canary_seeds": [7, 9],
                "native_ms": 1.0, "target_ms": 1.0,
                "ratio_target_over_native": 1.0,
            }
            doc, reason = ingest.ingest_receipt(
                _receipt([cell]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("no committed canonical .hs", reason)
            self.assertEqual(_ingest_main(tmp_path, _receipt([cell])), 2)
            self.assertFalse((tmp_path / "wave.json").exists())


class PositiveTier1MatrixTests(unittest.TestCase):
    """positive (+) leg: the whole tier1 matrix pairs and ingests."""

    def test_full_tier1_matrix_pairs_and_ingests_ok(self) -> None:
        """All 10 committed tier1 cells pair through run+canary and
        ingest to ``ok`` with committed SHAs and ratio ``1.0``."""
        committed = __import__("perf_dashboard").canonical_source_hashes()
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cells = []
            for cell_in in _tier1_cells():
                key = f"{cell_in['benchmark']}:{cell_in['variant']}"
                work = tmp_path / key.replace(":", "-")
                work.mkdir(parents=True)
                cell = _run_real_cell(work, cell_in, "clr")
                self.assertEqual(
                    cell["status"], cmb.STATUS_PAIRED,
                    msg=f"{key}: {cell.get('note')}")
                self.assertTrue(cell["seeded_canary_passed"],
                                msg=f"{key}: "
                                f"{cell.get('seeded_canary_note')}")
                self.assertEqual(cell["canonical_source_sha256"],
                                 committed[key])
                self.assertAlmostEqual(
                    cell["ratio_target_over_native"], 1.0, msg=key)
                cells.append(cell)
            rc = _ingest_main(tmp_path, _receipt(cells))
            self.assertEqual(rc, 0)
            verdict = json.loads(
                (tmp_path / "wave.json").read_text(encoding="utf-8"))
            self.assertEqual(verdict["schema"], ingest.VERDICT_SCHEMA)
            self.assertEqual(len(verdict["cells"]), len(EXPECTED_TIER1_KEYS))
            self.assertEqual(
                verdict["counts"]["verdict_counts"]["ok"],
                len(EXPECTED_TIER1_KEYS))
            for vcell in verdict["cells"]:
                key = f"{vcell['benchmark']}:{vcell['variant']}"
                self.assertEqual(vcell["verdict"], "ok")
                self.assertEqual(vcell["canonical_source_sha256"],
                                 committed[key])
                self.assertAlmostEqual(
                    vcell["ratio_target_over_native"], 1.0, msg=key)

    def test_tak_pairs_on_all_three_targets(self) -> None:
        """``tak`` -- deep recursion over the repaired lowering paths --
        pairs on ``clr``, ``wasmgc``, and ``llvm-pb`` (clang link leg)."""
        cell_in = next(
            c for c in _tier1_cells()
            if c["benchmark"] == "tak" and c["variant"] == "default")
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cells = []
            for target in ("clr", "wasmgc", "llvm-pb"):
                work = tmp_path / target
                work.mkdir(parents=True)
                cell = _run_real_cell(work, cell_in, target)
                self.assertEqual(
                    cell["status"], cmb.STATUS_PAIRED,
                    msg=f"tak/{target}: {cell.get('note')}")
                self.assertEqual(cell["verdict"], "ok")
                self.assertTrue(cell["seeded_canary_passed"])
                cells.append(cell)
            self.assertEqual(_ingest_main(tmp_path, _receipt(cells)), 0)


class NegativeMatrixRefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt matrix claims refused deterministically."""

    def test_matrix_tampered_sha_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            work.mkdir()
            cell_in = next(
                c for c in _tier1_cells() if c["benchmark"] == "tak")
            cell = _run_real_cell(work, cell_in, "clr")
            bad = copy.deepcopy(cell)
            digest = bad["canonical_source_sha256"]
            flipped = digest[:-1] + ("0" if digest[-1] != "0" else "1")
            bad["canonical_source_sha256"] = flipped
            bad["native_source_sha256"] = flipped
            bad["target_source_sha256"] = flipped
            doc, reason = ingest.ingest_receipt(
                _receipt([bad]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("INV-TEST-004", reason)
            self.assertEqual(_ingest_main(tmp_path, _receipt([bad])), 2)
            self.assertFalse((tmp_path / "wave.json").exists())

    def test_matrix_missing_canary_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            work.mkdir()
            cell_in = next(
                c for c in _tier1_cells() if c["benchmark"] == "nqueens")
            cell = _run_real_cell(work, cell_in, "clr")
            missing = copy.deepcopy(cell)
            del missing["seeded_canary_passed"]
            doc, _ = ingest.ingest_receipt(
                _receipt([missing]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertEqual(
                _ingest_main(tmp_path, _receipt([missing])), 2)
            self.assertFalse((tmp_path / "wave.json").exists())

    def test_matrix_stdout_mismatch_masquerade_refused(self) -> None:
        """A mismatch cell smuggling a ratio is refused (no ratio
        without byte-identical stdout)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            work.mkdir()
            cell_in = next(
                c for c in _tier1_cells() if c["benchmark"] == "collatz")
            cell = _run_real_cell(work, cell_in, "clr")
            smuggled = copy.deepcopy(cell)
            smuggled["status"] = cmb.STATUS_MISMATCH
            smuggled.pop("verdict", None)
            doc, reason = ingest.ingest_receipt(
                _receipt([smuggled]), ROOT / "benchmarks" / "suite",
                ROOT / "benchmarks" / "suite" / "manifest.json")
            self.assertIsNone(doc)
            self.assertIn("ratio", reason)

    def test_exec_path_routes_only_real_artifacts(self) -> None:
        """The runner exec path carries the compiled artifact to the
        real tool -- no live/mini/kernel fallback token (zero
        synthetic fallback, pinned for the Phase-4 matrix)."""
        source = SCRIPTS / "run_canonical_multibackend.py"
        body = source.read_text(encoding="utf-8")
        exec_region = body[body.index("def target_exec_command"):]
        exec_region = exec_region[:exec_region.index("def first_line")]
        for token in ("live-", "live_", "mini", "kernel", "synthetic",
                      "fallback", "standin", "stub-stdout", "canned"):
            self.assertNotIn(token, exec_region.lower(),
                             msg=f"fallback token in exec path: {token}")


if __name__ == "__main__":
    unittest.main()
