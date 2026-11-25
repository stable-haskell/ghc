# SPDX-License-Identifier: Apache-2.0
"""INV-TEST-004 retroactive quarantine triad (INV-QUAL-007).

regression: a synthetic pre-INV-TEST-004 snapshot — live non-JVM
cells, backend summaries, and NoFib slots with plain floats
(``tak: 1.44e-06 ms``, ``LLVM Phase B: 0.79x``, ``Wasmtime 47:
0.46x``), no emitter fingerprints and no provenance — leaks those
numbers into the rendered head-to-head tables and trips detector A7
(repro of the Wave 29-39 dashboard leak). The retroactive migration
moves every such row into ``synthetic_kernel_archive`` and the
hardened renderers emit ``n/a (pending canonical .hs compile --
INV-TEST-004)`` instead.

positive (+): snapshots carrying canonical ``accept`` provenance
(recorded ``backend_provenance`` verdicts, or a valid snapshot-level
claim with a 64-hex ``canonical_source_sha256`` plus
``seeded_canary_passed=True``) keep rendering their live,
boundary-checked, real-corpus ratios with zero A7 findings.

negative (-): missing ``provenance_mode``, a malformed (non-SHA-256)
source hash, ``False`` evidence flags, or emitter-named synthetic
payloads never authorize live rendering — they are refused or
quarantined, and the audit keeps failing closed with CRITICAL.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import audit_perf_dashboard as audit
import perf_dashboard as dash


def _synthetic_pre_gate_snapshot() -> dict:
    """Wave 29-39 shaped snapshot: synthetic floats, no provenance."""
    return {
        "id": "2026-11-24-post-wave39-darwin4",
        "timestamp": "2026-11-24T00:00:00Z",
        "commit": "wave39",
        "label": "synthetic pre-gate",
        "cells": {
            "tak:default": {
                "native_warm_ms": 0.14,
                "jvm_warm_ms": 0.26,
                "warm_ratio": 1.84,
                "clr_net10_warm_ratio": 0.96,
                "clr_net10_warm_ms": 0.091,
                "clr_net10_warm_native_ms": 0.095,
                "llvm_phaseb_warm_ratio": 0.79,
                "llvm_phaseb_warm_ms": 1.21,
                "llvm_phaseb_warm_native_ms": 2.03,
                "wasmgc_wasmtime47_warm_ratio": 0.46,
                "wasmgc_wasmtime47_warm_ms": 0.17,
                "wasmgc_wasmtime47_warm_native_ms": 0.28,
            },
        },
        "clr_net10_warm": {
            "paired_cells": 1, "resolved_cells": 1, "total_cells": 39,
            "geomean_ratio": 0.96, "median_ratio": 0.96,
            "min_ratio": 0.96, "max_ratio": 0.96},
        "llvm_phaseb_warm": {
            "paired_cells": 1, "resolved_cells": 1, "total_cells": 39,
            "geomean_ratio": 0.79, "median_ratio": 0.79,
            "min_ratio": 0.79, "max_ratio": 0.79},
        "wasmgc_nofib_summary": {
            "benchmarks": {"tak": {"ratio": 0.46}},
            "passed": 1, "total": 1, "geomean_ratio": 0.46},
    }


def _accept_provenance_snapshot() -> dict:
    """Same shape, but every non-JVM backend holds accept provenance."""
    snap = _synthetic_pre_gate_snapshot()
    snap["backend_provenance"] = {
        backend: [{
            "source": f"{backend}-canonical.json",
            "verdict": "accept",
            "reason": "INV-TEST-004: canonical-hs-pipeline verified",
        }]
        for backend in ("clr_net10", "llvm_phaseb", "wasmgc_wasmtime47")
    }
    snap["backend_provenance"]["wasmgc_wasmtime47"].append({
        "source": "wasmgc-nofib-canonical.json",
        "verdict": "accept",
        "reason": "INV-TEST-004: canonical-hs-pipeline NoFib verified",
    })
    return snap


class RetroQuarantineRegressionTests(unittest.TestCase):
    """regression leg: the pre-gate leak is reproduced, then closed."""

    def test_pre_gate_snapshot_trips_a7_before_migration(self) -> None:
        history = {"snapshots": [_synthetic_pre_gate_snapshot()]}
        findings = audit.detect_inv_test_004_history(history)
        self.assertTrue(findings)
        self.assertTrue(
            all(f["detector"] == "A7" and f["severity"] == "CRITICAL"
                for f in findings))
        backends = {f["backend"] for f in findings}
        self.assertIn("llvm_phaseb", backends)
        self.assertIn("wasmgc_wasmtime47", backends)

    def test_migration_moves_every_synthetic_row_to_archive(self) -> None:
        history = {"snapshots": [_synthetic_pre_gate_snapshot()]}
        stats = dash.retroactive_quarantine_history(history)
        self.assertEqual(stats["snapshots_scanned"], 1)
        self.assertEqual(stats["snapshots_quarantined"], 1)
        self.assertGreater(stats["cells_quarantined"], 0)
        self.assertGreater(stats["summaries_quarantined"], 0)
        self.assertGreater(stats["nofib_quarantined"], 0)
        snap = history["snapshots"][0]
        # Live claim fields are cleared (history preserved in archive).
        for entry in snap["cells"].values():
            for key in entry:
                self.assertFalse(
                    key.startswith(
                        ("clr_", "llvm_", "wasmgc_", "r2r_")),
                    msg=f"live synthetic key survived: {key}")
        for key in ("clr_net10_warm", "llvm_phaseb_warm",
                    "wasmgc_nofib_summary"):
            self.assertNotIn(key, snap)
        # JVM-side data is untouched by the quarantine.
        self.assertIn("warm_ratio", snap["cells"]["tak:default"])
        archive = snap["synthetic_kernel_archive"]
        self.assertIn("clr_net10", archive)
        self.assertIn("llvm_phaseb", archive)
        self.assertIn("wasmgc_nofib_summary", archive)
        # No A7 findings once everything is quarantined.
        self.assertEqual(audit.detect_inv_test_004_history(history), [])

    def test_rendered_tables_hide_synthetic_numbers_after_migration(
        self,
    ) -> None:
        history = {"snapshots": [_synthetic_pre_gate_snapshot()]}
        dash.retroactive_quarantine_history(history)
        md = dash.render_markdown(history)
        head_start = md.find("## Multi-backend summary")
        self.assertNotEqual(head_start, -1)
        # The quarantine archive intentionally preserves history (with
        # its numbers); only the head-to-head tables must be clean.
        head_tables = md[head_start:].split(
            dash.QUARANTINE_SECTION_TITLE)[0]
        for leaked in ("0.46x", "0.79x", "0.96x", "1.44e-06", "1.25e+07"):
            self.assertNotIn(leaked, head_tables)
        self.assertIn(dash.QUARANTINE_TEXT, head_tables)
        self.assertEqual(
            audit.detect_inv_test_004_markdown(md, history), [])


class CanonicalPositiveTests(unittest.TestCase):
    """positive (+) leg: canonical provenance renders live ratios."""

    def test_accept_provenance_renders_live_and_stays_clean(self) -> None:
        history = {"snapshots": [_accept_provenance_snapshot()]}
        # The migration is a no-op for provenanced snapshots.
        stats = dash.retroactive_quarantine_history(history)
        self.assertEqual(stats["snapshots_quarantined"], 0)
        snap = history["snapshots"][0]
        self.assertIn("clr_net10_warm", snap)
        self.assertAlmostEqual(
            snap["cells"]["tak:default"]["llvm_phaseb_warm_ratio"], 0.79)
        md = dash.render_markdown(history)
        self.assertIn("| LLVM Phase B | 0.79x | 0.79x | 1 | 1 |", md)
        self.assertIn("| Wasmtime 47 | 0.46x | 0.46x | 1 | 1 |", md)
        self.assertNotIn(dash.QUARANTINE_SECTION_TITLE, md)
        self.assertEqual(audit.detect_inv_test_004_history(history), [])
        self.assertEqual(
            audit.detect_inv_test_004_markdown(md, history), [])

    def test_snapshot_level_pin_provenance_authorizes_rendering(
        self,
    ) -> None:
        # Boundary case: a manifest-pinned snapshot-level claim (valid
        # 64-hex sha, all evidence flags True) authorizes live display.
        manifest_hash = dash.canonical_manifest_hash()
        self.assertIsNotNone(manifest_hash)
        snap = _synthetic_pre_gate_snapshot()
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": manifest_hash,
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        self.assertTrue(dash.backend_has_canonical_accept(snap, "clr_net10"))
        self.assertEqual(audit.detect_inv_test_004_provenance(snap), [])

    def test_scaling_gate_keeps_canonical_best_backend(self) -> None:
        scaling_data = {
            "programs": ["tak"],
            "cells": {
                "tak": {
                    "fast": {
                        "native": {"ms": 0.132},
                        "jvm_temurin": {"ms": 0.384},
                        "jvm_graalvm": {"ms": 0.622},
                        "clr": {"ms": 0.195},
                        "wasmgc": {"ms": 0.243},
                        "llvm": {"ms": 0.00104},
                    },
                },
            },
            "meta": {},
        }
        snap = _accept_provenance_snapshot()
        md = dash.render_nofib_scaling_gated_md(snap, scaling_data)
        self.assertIn("0.195", md)
        self.assertIn("LLVM", md)


class QuarantineNegativeTests(unittest.TestCase):
    """negative (-) leg: bad provenance never authorizes rendering."""

    def test_missing_provenance_mode_is_quarantined(self) -> None:
        snap = _synthetic_pre_gate_snapshot()
        snap["provenance"] = {
            "canonical_source_sha256": "a" * 64,
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        self.assertFalse(
            dash.backend_has_canonical_accept(snap, "clr_net10"))
        self.assertEqual(
            len(audit.detect_inv_test_004_provenance(snap)), 3)

    def test_malformed_source_sha_is_refused(self) -> None:
        snap = _synthetic_pre_gate_snapshot()
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": "not-a-sha256",
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        self.assertFalse(
            dash.backend_has_canonical_accept(snap, "llvm_phaseb"))
        history = {"snapshots": [snap]}
        dash.retroactive_quarantine_history(history)
        md = dash.render_markdown(history)
        head_tables = md[md.find("## Multi-backend summary"):].split(
            dash.QUARANTINE_SECTION_TITLE)[0]
        self.assertNotIn("0.79x", head_tables)
        self.assertEqual(audit.detect_inv_test_004_history(history), [])

    def test_false_evidence_flags_stay_quarantined(self) -> None:
        snap = _synthetic_pre_gate_snapshot()
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": "b" * 64,
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": False,
        }
        self.assertFalse(
            dash.backend_has_canonical_accept(snap, "wasmgc_wasmtime47"))

    def test_emitter_named_payload_never_renders_live(self) -> None:
        verdict, _reason = dash.gate_nonjvm_bench_payload(
            {"cells": [], "emitter": "WasmGcLiveWasiEmitter"}, ())
        self.assertEqual(verdict, "quarantine")

    def test_leaking_dashboard_markdown_is_critical(self) -> None:
        history = {"snapshots": [_synthetic_pre_gate_snapshot()]}
        md = "\n".join([
            "## Multi-backend summary (shared 1.00x native baseline)",
            "",
            "| Snapshot | Temurin warm | GraalVM warm | CoreCLR 10 warm | "
            "CoreCLR 10 cold | R2R cold | NativeAOT warm | "
            "LLVM Phase B warm | Wasmtime 47 warm |",
            "| --- | --- | --- | --- | --- | --- | --- | --- | --- |",
            "| `s` | 1.28x (35/39) | 1.36x (35/39) | 0.79x (39/39) | "
            "1.32x (39/39) | n/a | n/a | 0.21x (35/39) | 0.53x (39/39) |",
            "",
            "## Matched-cells head-to-head (`s`)",
            "",
            "| Backend | Overall geomean | Matched geomean | "
            "Matched cells | Resolved cells |",
            "| --- | --- | --- | --- | --- |",
            "| Wasmtime 47 | 0.46x | 0.41x | 34 | 39 |",
            "",
            "### NoFib · fast",
            "",
            "| program | input_size | Native ms | JVM-T ms | JVM-G ms | "
            "CLR ms | WasmGC ms | LLVM ms | best input/ms |",
            "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | "
            "---: |",
            "| tak | 18 | 0.132 | 0.384 | 0.622 | 0.195 | 0.243 | "
            "1.44e-06 | LLVM · Phase B 1.25e+07 |",
            "",
            "## Quarantined Synthetic-Kernel Archive (archived 0.46x kept)",
            "",
            "| archived warm geomean 0.46x over 39/39 cells |",
            "",
        ])
        findings = audit.detect_inv_test_004_markdown(md, history)
        modes = {f["mode"] for f in findings}
        self.assertEqual(
            modes, {"rendered-summary", "rendered-matched",
                    "rendered-scaling"})
        self.assertTrue(
            all(f["severity"] == "CRITICAL" for f in findings))

    def test_scaling_rows_quarantined_without_provenance(self) -> None:
        scaling_data = {
            "programs": ["tak"],
            "cells": {
                "tak": {
                    "fast": {
                        "native": {"ms": 0.132},
                        "jvm_temurin": {"ms": 0.384},
                        "jvm_graalvm": {"ms": 0.622},
                        "clr": {"ms": 0.195},
                        "wasmgc": {"ms": 0.243},
                        "llvm": {"ms": 1.44e-06},
                    },
                },
            },
            "meta": {},
        }
        snap = _synthetic_pre_gate_snapshot()
        md = dash.render_nofib_scaling_gated_md(snap, scaling_data)
        row = next(line for line in md.splitlines()
                   if line.startswith("| tak "))
        self.assertNotIn("1.44e-06", row)
        self.assertNotIn("0.195", row)
        self.assertNotIn("LLVM", row)
        self.assertEqual(row.count(dash.QUARANTINE_TEXT), 3)
        # JVM columns still render their real compiled numbers.
        self.assertIn("0.132", row)
        self.assertIn("0.384", row)


if __name__ == "__main__":
    unittest.main()
