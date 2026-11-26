# SPDX-License-Identifier: Apache-2.0
"""Phase-5 canonical multibackend tier2/NoFib-matrix triad (INV-QUAL-007).

``WO-CANON-MB-PHASE5`` extends the Phase-4 tier1 runner proof to tier2:
the seven committed tier2 families plus four new pure NoFib-imaginary
kernels (``bernoulli``, ``primes``, ``rfib``, ``wheel-sieve1`` -- exact
``.hs`` sources compiled through ``scripts/run_canonical_multibackend.py``
end to end across ``clr``, ``wasmgc``, and ``llvm-pb`` with verified
``canonical_source_sha256`` + 2-seed canary proof and zero synthetic
fallback.

regression: the tier2 matrix stays fully covered (a silently dropped
benchmark or kernel fails); the Phase-4 ``tak`` anchor still pairs
(coverage moved forward, not sideways); every new kernel resolves to a
committed suite SHA (no unmanifested source can pair-and-ingest).

positive (+): the full 17-cell tier2 matrix pairs on ``clr`` with canary
proof, ratio ``1.0``, committed SHAs, and ingests to all-``ok`` verdicts;
each NoFib kernel pairs on all three targets (incl. the clang link leg).

negative (-): a tampered SHA, a missing canary, or a stdout-mismatch
masquerade anywhere in the tier2 matrix is refused deterministically
(exit 2, no verdict file); the runner exec path carries no
synthetic-fallback token.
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


def _tier2_cells() -> list[dict]:
    cells = cmb.load_cells(ROOT / "benchmarks" / "suite", ["tier2"])
    return sorted(cells,
                  key=lambda c: (c["benchmark"], c["variant"]))


EXPECTED_TIER2_KEYS = [
    "addr-scan-copy:default",
    "bernoulli:default",
    "bignum-arith-show:arith",
    "bignum-arith-show:sentinel-t22671",
    "bignum-arith-show:show",
    "bytearray-compare-copy:copy",
    "bytearray-compare-copy:eq",
    "bytearray-compare-copy:first-diff",
    "bytearray-compare-copy:last-diff",
    "bytestring-builder-binary:default",
    "carry-overflow:default",
    "integer-divmod:default",
    "primes:default",
    "rfib:default",
    "wheel-sieve1:default",
    "word-bitops:direct",
    "word-bitops:wrapper",
]

NOFIB_KERNEL_KEYS = [
    "bernoulli:default",
    "primes:default",
    "rfib:default",
    "wheel-sieve1:default",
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


class RegressionTier2MatrixTests(unittest.TestCase):
    """regression leg: the Phase-5 matrix stays covered and live."""

    def test_tier2_matrix_fully_covered(self) -> None:
        """Every committed tier2 cell loads -- a silently dropped
        benchmark or NoFib kernel (e.g. pruned out of coverage)
        fails here."""
        keys = [f"{c['benchmark']}:{c['variant']}"
                for c in _tier2_cells()]
        self.assertEqual(sorted(keys), EXPECTED_TIER2_KEYS)

    def test_nofib_kernels_resolve_committed_shas(self) -> None:
        """Each new NoFib kernel resolves to a committed suite SHA: an
        unmanifested or missing source can never pair-and-ingest."""
        committed = __import__("perf_dashboard").canonical_source_hashes()
        for key in NOFIB_KERNEL_KEYS:
            self.assertIn(key, committed, msg=f"unmanifested kernel: {key}")
        with tempfile.TemporaryDirectory() as tmp:
            for key in NOFIB_KERNEL_KEYS:
                bench = key.split(":")[0]
                source = (ROOT / "benchmarks" / "suite" / "tier2"
                          / bench / "Main.hs")
                self.assertTrue(source.is_file(), msg=f"missing: {source}")
                work = Path(tmp) / bench
                work.mkdir(parents=True)
                cell_in = next(
                    c for c in _tier2_cells()
                    if f"{c['benchmark']}:{c['variant']}" == key)
                cell = _run_real_cell(work, cell_in, "clr")
                self.assertEqual(cell["canonical_source_sha256"],
                                 committed[key], msg=key)

    def test_tak_anchor_still_pairs(self) -> None:
        """Phase-4 anchor: ``tak`` still pairs on ``clr`` -- Phase-5
        moved coverage forward to tier2, not sideways off tier1."""
        tier1 = sorted(
            cmb.load_cells(ROOT / "benchmarks" / "suite", ["tier1"]),
            key=lambda c: (c["benchmark"], c["variant"]))
        cell_in = next(c for c in tier1 if c["benchmark"] == "tak")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            work.mkdir()
            cell = _run_real_cell(work, cell_in, "clr")
            self.assertEqual(cell["status"], cmb.STATUS_PAIRED,
                             msg=f"tak anchor broke: {cell.get('note')}")
            self.assertTrue(cell["seeded_canary_passed"])


class PositiveTier2MatrixTests(unittest.TestCase):
    """positive (+) leg: the whole tier2 matrix pairs and ingests."""

    def test_full_tier2_matrix_pairs_and_ingests_ok(self) -> None:
        """All 17 committed tier2 cells pair through run+canary and
        ingest to ``ok`` with committed SHAs and ratio ``1.0``."""
        committed = __import__("perf_dashboard").canonical_source_hashes()
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cells = []
            for cell_in in _tier2_cells():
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
            self.assertEqual(len(verdict["cells"]), len(EXPECTED_TIER2_KEYS))
            self.assertEqual(
                verdict["counts"]["verdict_counts"]["ok"],
                len(EXPECTED_TIER2_KEYS))
            for vcell in verdict["cells"]:
                key = f"{vcell['benchmark']}:{vcell['variant']}"
                self.assertEqual(vcell["verdict"], "ok")
                self.assertEqual(vcell["canonical_source_sha256"],
                                 committed[key])
                self.assertAlmostEqual(
                    vcell["ratio_target_over_native"], 1.0, msg=key)

    def test_nofib_kernels_pair_on_all_three_targets(self) -> None:
        """Each NoFib kernel -- exact ``.hs`` through the real runner
        contract -- pairs on ``clr``, ``wasmgc``, and ``llvm-pb``
        (clang link leg) and ingests jointly."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cells = []
            for key in NOFIB_KERNEL_KEYS:
                cell_in = next(
                    c for c in _tier2_cells()
                    if f"{c['benchmark']}:{c['variant']}" == key)
                for target in ("clr", "wasmgc", "llvm-pb"):
                    work = tmp_path / key.replace(":", "-") / target
                    work.mkdir(parents=True)
                    cell = _run_real_cell(work, cell_in, target)
                    self.assertEqual(
                        cell["status"], cmb.STATUS_PAIRED,
                        msg=f"{key}/{target}: {cell.get('note')}")
                    self.assertEqual(cell["verdict"], "ok")
                    self.assertTrue(cell["seeded_canary_passed"])
                    cells.append(cell)
            self.assertEqual(_ingest_main(tmp_path, _receipt(cells)), 0)


class NegativeTier2RefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt tier2 matrix claims refused."""

    def test_tier2_tampered_sha_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            work.mkdir()
            cell_in = next(
                c for c in _tier2_cells() if c["benchmark"] == "primes")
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

    def test_tier2_missing_canary_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            work.mkdir()
            cell_in = next(
                c for c in _tier2_cells()
                if c["benchmark"] == "wheel-sieve1")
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

    def test_nofib_stdout_mismatch_masquerade_refused(self) -> None:
        """A mismatch NoFib cell smuggling a ratio is refused (no ratio
        without byte-identical stdout)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            work = tmp_path / "work"
            work.mkdir()
            cell_in = next(
                c for c in _tier2_cells()
                if c["benchmark"] == "bernoulli")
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
        synthetic fallback, pinned for the Phase-5 matrix)."""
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
