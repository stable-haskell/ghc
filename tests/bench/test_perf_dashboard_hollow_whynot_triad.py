# SPDX-License-Identifier: Apache-2.0
"""Section 2 hollow ``why-not`` gap accounting (Batch 76 Slot 1C).

Full ``39/39`` multibackend cell accounting: every canonical receipt cell
that genuinely fails or declines compilation/execution keeps its exact
``why-not`` status + note in the ingested snapshot and renders as a
hollow dot with a ``why-not`` hover tooltip in Section 2
(``svg_dumbbell`` coverage columns), with gap counts annotated in the
summary. Paired cells still render solid dots; unverified/synthetic
cells never pollute paired geomeans (INV-TEST-004).

Test triad (INV-QUAL-007):

* Regression: failed/gap receipt cells were dropped silently pre-fix
  (no ``{backend}_why_not`` key, no hollow dot, ``·`` marker only).
  Post-fix the exact ``why-not`` status + note survives into the
  snapshot JSON, the hollow SVG dot, and its tooltip.
* Positive (+): a mixed paired + failed + ``wasm-invoke-ok`` receipt
  ingests cleanly across ``clr``/``llvm-pb``/``wasmgc``, renders solid
  paired dots plus hollow ``why-not`` dots, and excludes failed cells
  from every geomean.
* Negative (-): a synthetic/unverified cell claiming ``paired``
  without INV-TEST-004 SHA/stdout proof fails closed (tampered claim
  refuses the whole ingest; proof-incomplete paired records become
  ``why-not`` gaps, never ratios).
"""

from __future__ import annotations

import json
import tempfile
import unittest
from pathlib import Path

import sys

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash

import run_canonical_multibackend as cmb
import run_canonical_multibackend_suite35 as s35


RECEIPT_SCHEMA = "ghcjvm-canonical-multibackend-receipt-v1"
SUITE_ROOT = ROOT / "benchmarks" / "suite"

_CANONICAL_BACKENDS = (
    ("clr", "clr_net10"),
    ("llvm-pb", "llvm_phaseb"),
    ("wasmgc", "wasmgc_wasmtime47"),
)


def _bench_cell(benchmark: str, runtime: str, ratio: float,
                variant: str = "default") -> dict:
    return {
        "benchmark": benchmark, "variant": variant, "mode": "warm-jit",
        "runtime": runtime, "blocks": 3,
        "native_blocks": 3, "jvm_blocks": 3,
        "native_mean_ns": 1.0e6, "jvm_mean_ns": ratio * 1.0e6,
        "ratio": ratio, "classification": "regression",
    }


def _paired_cell(benchmark: str, target: str, ratio: float,
                 hashes: dict[str, str], native_ms: float = 1.0) -> dict:
    cell_id = f"{benchmark}:default"
    seed1 = 1
    seed2 = cmb.canary_seed(seed1)
    return {
        "benchmark": benchmark, "variant": "default", "tier": "tier1",
        "target": target,
        "source": f"benchmarks/suite/tier1/{benchmark}/Main.hs",
        "status": "paired", "verdict": "ok",
        "note": (f"byte-identical stdout (100B); n=3 samples each side; "
                 f"seeded_canary_passed=True"),
        "native_ms": native_ms, "target_ms": native_ms * ratio,
        "ratio_target_over_native": ratio,
        "provenance_mode": "canonical-hs-pipeline",
        "canonical_source_sha256": hashes[cell_id],
        "native_source_sha256": hashes[cell_id],
        "target_source_sha256": hashes[cell_id],
        "same_argv": True, "stdout_byte_identical": True,
        "seeded_canary_passed": True,
        "seeded_canary_seeds": [seed1, seed2],
    }


def _gap_cell(benchmark: str, target: str, status: str,
              note: str) -> dict:
    return {
        "benchmark": benchmark, "variant": "default", "tier": "tier1",
        "target": target,
        "source": f"benchmarks/suite/tier1/{benchmark}/Main.hs",
        "status": status,
        "verdict": ("unsupported" if status == "unsupported-canonical-gap"
                    else "compile_error"),
        "note": note,
    }


def _receipt(cells: list[dict]) -> dict:
    paired = [c for c in cells if c.get("status") == "paired"
              and c.get("seeded_canary_passed") is True
              and c.get("same_argv") is True
              and c.get("stdout_byte_identical") is True
              and isinstance(c.get("canonical_source_sha256"), str)]
    claim = {f"{c['benchmark']}:{c['variant']}":
             c["canonical_source_sha256"] for c in paired}
    proven = bool(paired)
    return {
        "schema": RECEIPT_SCHEMA,
        "campaign": "suite35",
        "timestamp": "2026-11-28T00:00:00Z",
        "host": "test-host",
        "toolchain": {"ghc": "9.14", "dotnet": "10.0",
                      "wasmtime": "47.0", "clang": "19.0"},
        "invocation": {"benchmarks": "all-35",
                       "targets": ["clr", "llvm-pb", "wasmgc"]},
        "counts": {"programs": 35, "cells": len(cells),
                   "paired": len(paired)},
        "provenance": {
            "provenance_mode": "canonical-hs-pipeline",
            "same_argv": proven,
            "stdout_byte_identical": proven,
            "seeded_canary_passed": proven,
            "canonical_source_sha256": claim,
            "paired_cells": len(paired),
        },
        "cells": cells,
    }


def _write_json(tmp: Path, name: str, payload: dict) -> Path:
    target = tmp / name
    target.write_text(json.dumps(payload), encoding="utf-8")
    return target


class HollowWhyNotTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.hashes = dash.canonical_source_hashes()
        for cell_id in ("fib:default", "tak:default"):
            assert cell_id in cls.hashes, (
                f"canonical suite must pin {cell_id}")

    def _ingest_mixed_receipt(self, tmp: Path) -> tuple[Path, dict]:
        """Two-snapshot history: JVM base + canonical receipt merge."""
        history_path = tmp / "perf-history.json"
        jvm = [_bench_cell("fib", "temurin", 10.0),
               _bench_cell("tak", "temurin", 4.0)]
        jvm_path = _write_json(tmp, "jvm.json", {"cells": jvm})
        self.assertEqual(dash.main([
            "--history", str(history_path),
            "--ingest-bench-json", str(jvm_path),
            "--id", "s-base",
        ]), 0)
        self.assertEqual(dash.main([
            "--history", str(history_path),
            "--ingest-bench-json", str(jvm_path),
            "--id", "s-canon",
        ]), 0)
        receipt = _receipt([
            _paired_cell("fib", "llvm-pb", 2.0, self.hashes),
            _gap_cell("fib", "clr", "unsupported-canonical-gap",
                      "CANONICAL_COMPILE_UNSUPPORTED stage=clr: "
                      "no .NET codegen for integer-divmod primop"),
            _gap_cell("fib", "wasmgc", "target-execute-failed",
                      "wasm invocation failed (executor wasmtime rc=1): "
                      "trap"),
            _gap_cell("tak", "llvm-pb", "target-execute-failed",
                      "clang link of target .bc failed: undefined symbol"),
            _paired_cell("tak", "clr", 3.0, self.hashes),
            _gap_cell("tak", "wasmgc", "wasm-invoke-ok",
                      "worker-entry $wtak invoked live under wasmtime "
                      "(arity 3); outputs distinct: True; target_ms=0.042; "
                      "no native harness denominator, no ratio recorded"),
        ])
        receipt_path = _write_json(tmp, "receipt.json", receipt)
        rc = dash.main([
            "--history", str(history_path),
            "--ingest-clr-bench-json", str(receipt_path),
            "--ingest-llvm-bench-json", str(receipt_path),
            "--ingest-wasm-bench-json", str(receipt_path),
            "--id", "s-canon",
            "--allow-partial-backend-cells",
        ])
        self.assertEqual(rc, 0)
        history = dash.load_history(history_path)
        snap = next(s for s in history["snapshots"]
                    if s["id"] == "s-canon")
        return history_path, snap

    def test_regression_gap_cells_keep_exact_why_not(self) -> None:
        """Failed/gap cells were dropped silently pre-fix; post-fix the
        exact ``why-not`` status + note survives in snapshot JSON."""
        with tempfile.TemporaryDirectory() as tmp:
            _, snap = self._ingest_mixed_receipt(Path(tmp))
            fib = snap["cells"]["fib:default"]
            clr_why = fib.get("clr_net10_why_not")
            self.assertIsInstance(clr_why, dict)
            assert isinstance(clr_why, dict)
            self.assertEqual(clr_why["status"],
                             "unsupported-canonical-gap")
            self.assertEqual(clr_why["reason"],
                             "CANONICAL_COMPILE_UNSUPPORTED stage=clr: "
                             "no .NET codegen for integer-divmod primop")
            wasm_why = fib.get("wasmgc_wasmtime47_why_not")
            self.assertIsInstance(wasm_why, dict)
            assert isinstance(wasm_why, dict)
            self.assertEqual(wasm_why["status"], "target-execute-failed")
            tak = snap["cells"]["tak:default"]
            self.assertEqual(
                tak["llvm_phaseb_why_not"]["status"],
                "target-execute-failed")
            invoke_why = tak.get("wasmgc_wasmtime47_why_not")
            self.assertIsInstance(invoke_why, dict)
            assert isinstance(invoke_why, dict)
            self.assertEqual(invoke_why["status"], "wasm-invoke-ok")
            self.assertIn("no native harness denominator",
                          invoke_why["reason"])

    def test_positive_mixed_receipt_paired_and_hollow(self) -> None:
        """Mixed paired + failed + ``wasm-invoke-ok`` ingests cleanly:
        solid paired dots, hollow ``why-not`` dots, failed cells out of
        every geomean."""
        with tempfile.TemporaryDirectory() as tmp:
            _, snap = self._ingest_mixed_receipt(Path(tmp))
            fib = snap["cells"]["fib:default"]
            tak = snap["cells"]["tak:default"]
            # Solid paired cells carry exact ratios ...
            self.assertAlmostEqual(fib["llvm_phaseb_warm_ratio"], 2.0)
            self.assertAlmostEqual(tak["clr_net10_warm_ratio"], 3.0)
            # ... and nothing else does.
            self.assertIsNone(fib.get("clr_net10_warm_ratio"))
            self.assertIsNone(fib.get("wasmgc_wasmtime47_warm_ratio"))
            self.assertIsNone(tak.get("llvm_phaseb_warm_ratio"))
            self.assertIsNone(tak.get("wasmgc_wasmtime47_warm_ratio"))
            # Paired summaries cover exactly the proven cells.
            self.assertEqual(snap["llvm_phaseb_warm"]["paired_cells"], 1)
            self.assertAlmostEqual(
                snap["llvm_phaseb_warm"]["geomean_ratio"], 2.0)
            self.assertEqual(snap["clr_net10_warm"]["paired_cells"], 1)
            self.assertAlmostEqual(
                snap["clr_net10_warm"]["geomean_ratio"], 3.0)
            # A repaired cell clears its gap marker: re-pair fib/clr by
            # hand is out of scope here; instead assert the paired tak
            # cell carries no stale gap marker.
            self.assertNotIn("clr_net10_why_not", tak)
            self.assertNotIn("llvm_phaseb_why_not", fib)

    def test_positive_section2_hollow_dots_and_gap_counts(self) -> None:
        """Section 2 renders merged ``dot-hollow`` circles with exact
        why-not tooltips plus annotated gap counts."""
        with tempfile.TemporaryDirectory() as tmp:
            history_path, _ = self._ingest_mixed_receipt(Path(tmp))
            history = dash.load_history(history_path)
            html = dash.render_html(history)
            # Hollow gap dots in backend stroke colors, positioned
            # on their rows (fib row y=68, tak row y=98) ...
            self.assertIn('class="dot-hollow"', html)
            self.assertIn('fill="var(--bg-surface)"', html)
            self.assertIn('stroke="#0072b2"', html)
            self.assertIn('cy="68.0"', html)
            self.assertIn('cy="98.0"', html)
            self.assertRegex(
                html,
                r'<circle class="dot-hollow"[^>]*cy="[0-9.]+"')
            self.assertIn(
                "CoreCLR 10 \u00b7 fib:default: unsupported-canonical-gap "
                "\u2014 CANONICAL_COMPILE_UNSUPPORTED stage=clr: "
                "no .NET codegen for integer-divmod primop", html)
            self.assertIn("Wasmtime 47 \u00b7 tak:default: wasm-invoke-ok",
                          html)
            # ... next to solid paired dots ...
            self.assertIn('data-backend="llvm_phaseb"', html)
            self.assertIn('data-backend="clr_net10"', html)
            # ... with gap counts annotated in coverage + legend.
            self.assertIn("1 gap", html)
            self.assertIn("CoreCLR 10 warm coverage (1/2 cells, 1 gap)",
                          html)

    def test_positive_full_suite_35_genuinely_accounted(self) -> None:
        """All 39/39 programs are paired-or-gapped per backend, never
        fabricated: exactly one proven pairing plus honest ``why-not``
        gaps everywhere else, with zero gapless-ratio-less cells."""
        programs = sorted(
            {c["benchmark"]
             for c in s35.load_suite35_cells(SUITE_ROOT)})
        self.assertEqual(len(programs), dash.EXPECTED_CANONICAL_CELLS)
        self.assertEqual(dash.EXPECTED_CANONICAL_CELLS, 39)
        cells: list[dict] = [
            _paired_cell("fib", "llvm-pb", 2.0, self.hashes)]
        for program in programs:
            for target, _ in _CANONICAL_BACKENDS:
                if program == "fib" and target == "llvm-pb":
                    continue
                cells.append(_gap_cell(
                    program, target, "unsupported-canonical-gap",
                    f"CANONICAL_COMPILE_UNSUPPORTED stage={target}: "
                    f"full-suite accounting probe for {program}"))
        self.assertEqual(len(cells),
                         1 + (len(programs) * 3 - 1))
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            receipt_path = _write_json(
                tmp_path, "full35.json", _receipt(cells))
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(receipt_path),
                "--ingest-llvm-bench-json", str(receipt_path),
                "--ingest-wasm-bench-json", str(receipt_path),
                "--id", "s-full35",
                "--allow-partial-backend-cells",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            accounted = {cid.split(":")[0] for cid in snap["cells"]}
            self.assertEqual(accounted, set(programs))
            for program in programs:
                cell_id = f"{program}:default"
                entry = snap["cells"][cell_id]
                for target, backend in _CANONICAL_BACKENDS:
                    if program == "fib" and target == "llvm-pb":
                        self.assertAlmostEqual(
                            entry[f"{backend}_warm_ratio"], 2.0)
                        self.assertNotIn(f"{backend}_why_not", entry)
                        continue
                    self.assertIsNone(
                        entry.get(f"{backend}_warm_ratio"),
                        msg=f"{cell_id} {backend} must carry no ratio")
                    why = entry.get(f"{backend}_why_not")
                    self.assertIsInstance(
                        why, dict,
                        msg=f"{cell_id} {backend} must carry a why-not")
                    assert isinstance(why, dict)
                    self.assertEqual(
                        why["status"], "unsupported-canonical-gap")
            self.assertEqual(
                snap["llvm_phaseb_warm"]["paired_cells"], 1)
            for backend in ("clr_net10", "wasmgc_wasmtime47"):
                summary = snap.get(f"{backend}_warm", {})
                self.assertEqual(summary.get("paired_cells", 0), 0)

    def test_negative_tampered_claim_refuses(self) -> None:
        """A receipt whose provenance claim fails INV-TEST-004
        verification refuses fail-closed (exit 2, history untouched)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            cells = [_paired_cell("fib", "llvm-pb", 2.0, self.hashes)]
            receipt = _receipt(cells)
            real = receipt["provenance"]["canonical_source_sha256"][
                "fib:default"]
            flip = "0" if real[-1] != "0" else "1"
            receipt["provenance"]["canonical_source_sha256"][
                "fib:default"] = real[:-1] + flip
            receipt_path = _write_json(tmp_path, "tampered.json", receipt)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-llvm-bench-json", str(receipt_path),
                "--id", "s-tampered",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 2)
            history = dash.load_history(history_path)
            self.assertEqual(history["snapshots"], [])

    def test_negative_unproven_paired_claim_becomes_gap(self) -> None:
        """A ``paired``-status cell without complete per-cell proof
        (failed canary, hash outside the verified claim) never enters
        a geomean: it lands as a ``why-not`` gap instead."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            good = _paired_cell("fib", "llvm-pb", 2.0, self.hashes)
            bad = _paired_cell("tak", "llvm-pb", 9.9, self.hashes)
            bad["seeded_canary_passed"] = False
            bad["note"] = ("seeded canary failed: constant output "
                           "across seeds 1/2")
            bad["canonical_source_sha256"] = "f" * 64
            receipt = _receipt([good, bad])
            # The verified claim covers only the proven cell.
            self.assertEqual(
                set(receipt["provenance"]
                    ["canonical_source_sha256"]), {"fib:default"})
            receipt_path = _write_json(tmp_path, "unproven.json", receipt)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-llvm-bench-json", str(receipt_path),
                "--id", "s-unproven",
                "--allow-partial-backend-cells",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]["llvm_phaseb_warm_ratio"],
                2.0)
            self.assertIsNone(
                snap["cells"]["tak:default"].get(
                    "llvm_phaseb_warm_ratio"))
            why = snap["cells"]["tak:default"].get("llvm_phaseb_why_not")
            self.assertIsInstance(why, dict)
            self.assertAlmostEqual(
                snap["llvm_phaseb_warm"]["geomean_ratio"], 2.0)
            self.assertEqual(
                snap["llvm_phaseb_warm"]["paired_cells"], 1)


if __name__ == "__main__":
    unittest.main()
