# SPDX-License-Identifier: Apache-2.0
"""INV-TEST-004 provenance gate tests (INV-QUAL-007 triad).

regression: Wave 39 synthetic-kernel ingestion (WasmGC ``0.46x`` /
LLVM-PB ``0.79x`` / CLR ``1.12x`` hand-emitted kernel ratios carrying
emitter fingerprints) is quarantined to ``synthetic_kernel_archive``
and renders ``n/a (pending canonical .hs compile -- INV-TEST-004)``
instead of head-to-head ``.hs``-compiler ratios (repro of the Wave 39
anti-cheat defect, INV-QUAL-007 regression leg).

positive (+): a valid ``canonical-hs-pipeline`` summary with matching
committed ``benchmarks/suite/**`` SHA-256 hashes, identical argv,
byte-identical stdout, and a passing 2-seed canary is accepted and
rendered in the head-to-head table (valid general, boundary, and
real-corpus inputs across the repaired gate).

negative (-): mismatched ``canonical_source_sha256``, missing or
non-canonical provenance, ``False`` evidence flags, prebaked constant
stdout failing the 2-seed canary, and newly added ``*LiveKernels*.hs``
emitter modules are deterministically refused fail-closed (corrupt /
invalid / adversarial inputs rejected, never silently misrendered).
"""
from __future__ import annotations

import argparse
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import audit_perf_dashboard as audit
import lint_ghc_quality as lint
import perf_dashboard as dash
import run_canonical_multibackend as cmb


def _bench_entry(benchmark: str, runtime: str, ratio: float,
                 variant: str = "default", extra: dict | None = None,
                 native_ms: float = 1.0) -> dict:
    entry = {
        "benchmark": benchmark, "variant": variant, "mode": "warm-jit",
        "runtime": runtime, "blocks": 3,
        "native_blocks": 3, "jvm_blocks": 3,
        "native_mean_ns": native_ms * 1e6,
        "jvm_mean_ns": native_ms * ratio * 1e6, "ratio": ratio,
        "classification": "regression",
    }
    if extra:
        entry.update(extra)
    return entry


def _write_payload(tmp: Path, name: str, payload: dict) -> Path:
    target = tmp / name
    target.write_text(json.dumps(payload), encoding="utf-8")
    return target


def _wave39_payload(runtime: str, marker: str, ratio: float) -> dict:
    """Wave 39 style hand-emitted kernel summary (synthetic corpus)."""
    return {"cells": [
        _bench_entry(f"kernel{i:02d}", runtime, ratio,
                     extra={"emitter": marker,
                            "note": f"hand-emitted by {marker}"})
        for i in range(5)
    ]}


def _canonical_payload(cells: list[dict], hashes: dict[str, str]) -> dict:
    return {
        "provenance": {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": {
                c: hashes[c] for c in
                {f"{e['benchmark']}:{e['variant']}" for e in cells}
            },
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        },
        "cells": cells,
    }


class RegressionQuarantineTests(unittest.TestCase):
    """regression leg: Wave 39 synthetic ratios must be quarantined."""

    def test_wave39_synthetic_bench_payloads_quarantined(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            wasm = _write_payload(
                tmp_path, "wasm.json",
                _wave39_payload("wasmgc", "WasmGcLiveWasiEmitter", 0.46))
            llvm = _write_payload(
                tmp_path, "llvm.json",
                _wave39_payload("llvm", "LlvmPhaseBExpandedCorpusV2",
                                0.79))
            clr = _write_payload(
                tmp_path, "clr.json",
                _wave39_payload("clr", "ClrLiveKernelsTier3", 1.12))
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-wasm-bench-json", str(wasm),
                "--ingest-llvm-bench-json", str(llvm),
                "--ingest-clr-bench-json", str(clr),
                "--id", "s-wave39",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            archive = snap.get("synthetic_kernel_archive")
            self.assertIsInstance(archive, dict)
            for backend in ("wasmgc_wasmtime47", "llvm_phaseb",
                            "clr_net10"):
                self.assertIn(backend, archive)
            # Nothing synthetic reaches head-to-head cells or summaries.
            for entry in snap["cells"].values():
                for key in ("wasmgc_wasmtime47_warm_ratio",
                            "llvm_phaseb_warm_ratio",
                            "clr_net10_warm_ratio"):
                    self.assertIsNone(entry.get(key))
            for key in ("wasmgc_wasmtime47_warm", "llvm_phaseb_warm",
                        "clr_net10_warm"):
                self.assertNotIn(key, snap)
            self.assertAlmostEqual(
                archive["wasmgc_wasmtime47"]["warm"]["geomean_ratio"],
                0.46)
            self.assertAlmostEqual(
                archive["llvm_phaseb"]["warm"]["geomean_ratio"], 0.79)
            self.assertAlmostEqual(
                archive["clr_net10"]["warm"]["geomean_ratio"], 1.12)

    def test_quarantined_snapshot_renders_na_not_ratios(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            wasm = _write_payload(
                tmp_path, "wasm.json",
                _wave39_payload("wasmgc", "WasmGcLiveWasiEmitter", 0.46))
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-wasm-bench-json", str(wasm),
                "--id", "s-wave39",
                "--allow-partial-backend-cells",
                "--render",
                "--md-out", str(tmp_path / "dash.md"),
                "--html-out", str(tmp_path / "dash.html"),
            ]), 0)
            history = dash.load_history(history_path)
            md = dash.render_markdown(history)
            html = dash.render_html(history)
            self.assertIn(dash.QUARANTINE_TEXT, md)
            self.assertIn(dash.QUARANTINE_SECTION_TITLE, md)
            self.assertIn("0.46x", md)
            self.assertIn(dash.QUARANTINE_TEXT, html)
            self.assertIn(dash.QUARANTINE_SECTION_TITLE, html)
            # The archived ratio never leaks into the head-to-head table.
            head = dash.matched_head_to_head(
                history["snapshots"][0].get("cells", {}))
            self.assertNotIn("wasmgc_wasmtime47", head)


class PositiveProvenanceTests(unittest.TestCase):
    """positive (+) leg: verified canonical claims ingest and render."""

    def test_valid_canonical_provenance_accepted_and_rendered(self) -> None:
        hashes = dash.canonical_source_hashes()
        self.assertIn("collatz:default", hashes)
        self.assertIn("fib:default", hashes)
        cells = [_bench_entry("collatz", "clr_net10", 1.5),
                 _bench_entry("fib", "clr_net10", 2.5)]
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_payload(
                tmp_path, "clr.json", _canonical_payload(cells, hashes))
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(bench),
                "--id", "s-canonical",
                "--allow-partial-backend-cells",
                "--render",
                "--md-out", str(tmp_path / "dash.md"),
                "--html-out", str(tmp_path / "dash.html"),
            ])
            self.assertEqual(rc, 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertAlmostEqual(
                snap["cells"]["collatz:default"]
                ["clr_net10_warm_ratio"], 1.5)
            self.assertAlmostEqual(
                snap["clr_net10_warm"]["geomean_ratio"], (1.5 * 2.5) ** 0.5)
            prov = snap.get("backend_provenance", {}).get("clr_net10", [])
            self.assertTrue(any(r.get("verdict") == "accept"
                                for r in prov))
            md = (tmp_path / "dash.md").read_text(encoding="utf-8")
            self.assertIn("| CoreCLR 10 | 1.94x | 1.94x | 2 | 2 |", md)
            self.assertNotIn(dash.QUARANTINE_SECTION_TITLE, md)

    def test_manifest_pin_provenance_accepted(self) -> None:
        manifest_hash = dash.canonical_manifest_hash()
        self.assertIsNotNone(manifest_hash)
        provenance = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": manifest_hash,
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        ok, reason = dash.verify_nonjvm_provenance(provenance, ["x"])
        self.assertTrue(ok, msg=reason)
        self.assertEqual(
            dash.gate_nonjvm_bench_payload(
                {"provenance": provenance, "cells": []})[0], "accept")

    def test_legacy_claim_free_payload_still_ingests(self) -> None:
        cells = [_bench_entry("fib", "clr", 3.0)]
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_payload(tmp_path, "clr.json", {"cells": cells})
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(bench),
                "--id", "s-legacy",
                "--allow-partial-backend-cells",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]["clr_net10_warm_ratio"], 3.0)

    def test_valid_nofib_provenance_attached(self) -> None:
        payload = {
            "provenance": {
                "provenance_mode": "canonical-hs-pipeline",
                "canonical_source_sha256": "a" * 64,
                "same_argv": True,
                "stdout_byte_identical": True,
                "seeded_canary_passed": True,
            },
            "results": [{
                "benchmark": "nofib-ok-0", "category": "imaginary",
                "ok": True, "status": "ok (byte-identical)",
                "ratio_jvm_native": 2.0,
            }],
        }
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            jvm = _write_payload(
                tmp_path, "jvm.json",
                {"cells": [_bench_entry("fib", "temurin", 10.0)]})
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(jvm), "--id", "s",
            ]), 0)
            nofib = _write_payload(tmp_path, "nofib.json", payload)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-nofib-json", str(nofib),
                "--id", "s",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertEqual(snap["clr_nofib_summary"]["passed"], 1)

    def test_seeded_canary_passes_on_varying_outputs(self) -> None:
        native = {1: b"result seed=1\n", 2: b"result seed=2\n"}
        target = {1: b"result seed=1\n", 2: b"result seed=2\n"}
        passed, reason = cmb.verify_seeded_canary(native, target)
        self.assertTrue(passed, msg=reason)
        self.assertNotEqual(cmb.canary_seed(1), 1)
        self.assertNotEqual(cmb.canary_seed(0), 0)

    def test_run_cell_records_provenance_with_passing_canary(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            source = work / "Main.hs"
            source.write_text("module Main where\nmain = putStrLn \"hi\"\n",
                              encoding="utf-8")
            script = (
                "#!/bin/sh\n"
                "SEED=''; OUT=''\n"
                "for a in \"$@\"; do case \"$a\" in --seed=*) "
                "SEED=\"${a#--seed=}\";; --metrics-out=*) "
                "OUT=\"${a#--metrics-out=}\";; esac; done\n"
                "printf 'sample 0 seed=1 result=42 wall_ns=1000000\\n"
                "sample 1 seed=2 result=43 wall_ns=2000000\\n' > \"$OUT\"\n"
                "printf \"result seed=%s\\n\" \"$SEED\"\n"
            )
            ghc = work / "fake-ghc"
            native_template = work / "native-template"
            native_template.write_text(script, encoding="utf-8")
            native_template.chmod(0o755)
            ghc.write_text(
                "#!/bin/sh\n"
                "OUT=''; while [ $# -gt 0 ]; do case \"$1\" in -o) "
                "OUT=\"$2\"; shift 2;; *) shift;; esac; done\n"
                f"cp {work}/native-template \"$OUT\"\nchmod 755 \"$OUT\"\n",
                encoding="utf-8")
            ghc.chmod(0o755)
            compiler = work / "fake-compiler"
            compiler.write_text(
                "#!/bin/sh\n"
                "ART=''; while [ $# -gt 0 ]; do case \"$1\" in --out) "
                "ART=\"$2\"; shift 2;; *) shift;; esac; done\n"
                "printf 'fake-dll' > \"$ART\"\n"
                "echo 'CANONICAL_COMPILE_OK target=clr'\n",
                encoding="utf-8")
            compiler.chmod(0o755)
            dotnet = work / "fake-dotnet"
            dotnet.write_text(script, encoding="utf-8")
            dotnet.chmod(0o755)
            args = argparse.Namespace(
                ghc=str(ghc), dotnet=str(dotnet), wasmtime="wasmtime",
                clang="clang", compiler=str(compiler), libdir="fake",
                timeout=60, iterations=1, warmup=0, seed=1)
            cell = {"benchmark": "fib", "variant": "default",
                    "tier": "tier1", "source": str(source),
                    "parameters": {}}
            got = cmb.run_cell(cell, "clr", args, work, work,
                               work / "cells")
            self.assertEqual(got["status"], cmb.STATUS_PAIRED,
                             msg=str(got.get("note")))
            self.assertEqual(got["provenance_mode"],
                             "canonical-hs-pipeline")
            self.assertEqual(got["canonical_source_sha256"],
                             got["native_source_sha256"])
            self.assertTrue(got["same_argv"])
            self.assertTrue(got["stdout_byte_identical"])
            self.assertTrue(got["seeded_canary_passed"],
                            msg=str(got.get("seeded_canary_note")))


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt claims refused fail-closed."""

    def test_mismatched_source_sha_refused(self) -> None:
        provenance = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": {"collatz:default": "0" * 64},
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        ok, reason = dash.verify_nonjvm_provenance(
            provenance, ["collatz:default"])
        self.assertFalse(ok)
        self.assertIn("INV-TEST-004", reason)
        self.assertEqual(
            dash.gate_nonjvm_bench_payload(
                {"provenance": provenance, "cells": []},
                ["collatz:default"])[0], "refuse")

    def test_cli_refuses_invalid_provenance_claim(self) -> None:
        bad = dict(_canonical_payload(
            [_bench_entry("collatz", "clr_net10", 1.5)],
            {"collatz:default": "0" * 64})["provenance"])
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_payload(
                tmp_path, "clr.json",
                {"provenance": bad,
                 "cells": [_bench_entry("collatz", "clr_net10", 1.5)]})
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(bench),
                "--id", "s-bad",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 2)
            self.assertFalse(history_path.exists())

    def test_missing_provenance_claim_refused(self) -> None:
        ok, reason = dash.verify_nonjvm_provenance({}, ["a:default"])
        self.assertFalse(ok)
        self.assertIn("missing provenance", reason)
        ok, _ = dash.verify_nonjvm_provenance(None, ["a:default"])
        self.assertFalse(ok)
        self.assertEqual(
            dash.gate_nonjvm_bench_payload(
                {"provenance": {}, "cells": []})[0], "refuse")
        self.assertEqual(
            dash.gate_nonjvm_bench_payload(
                {"provenance": {"provenance_mode": "hand-emitted"},
                 "cells": []})[0], "refuse")

    def test_false_evidence_flags_refused(self) -> None:
        for flag in ("same_argv", "stdout_byte_identical",
                     "seeded_canary_passed"):
            provenance = {
                "provenance_mode": "canonical-hs-pipeline",
                "canonical_source_sha256": dash.canonical_manifest_hash(),
                "same_argv": True,
                "stdout_byte_identical": True,
                "seeded_canary_passed": True,
            }
            provenance[flag] = False
            ok, reason = dash.verify_nonjvm_provenance(provenance, [])
            self.assertFalse(ok, msg=flag)
            self.assertIn(flag, reason)

    def test_prebaked_constant_stdout_fails_canary(self) -> None:
        constant = {1: b"prebaked\n", 2: b"prebaked\n"}
        passed, reason = cmb.verify_seeded_canary(constant, dict(constant))
        self.assertFalse(passed)
        self.assertIn("constant", reason)
        # Target/native mismatch on one seed is also a hard failure.
        passed, reason = cmb.verify_seeded_canary(
            {1: b"a\n", 2: b"b\n"}, {1: b"a\n", 2: b"CHEAT\n"})
        self.assertFalse(passed)
        self.assertIn("differs", reason)
        # A single seed can never prove seed-sensitivity.
        passed, _ = cmb.verify_seeded_canary({1: b"a\n"}, {1: b"a\n"})
        self.assertFalse(passed)

    def test_nofib_markers_quarantined_bad_provenance_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            jvm = _write_payload(
                tmp_path, "jvm.json",
                {"cells": [_bench_entry("fib", "temurin", 10.0)]})
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(jvm), "--id", "s",
            ]), 0)
            marked = {
                "generator": "WasmGcLiveWasiEmitter",
                "results": [{
                    "benchmark": "kernel-0", "category": "synthetic",
                    "ok": True, "status": "ok (byte-identical)",
                    "ratio_jvm_native": 0.46,
                }],
            }
            marked_path = _write_payload(tmp_path, "marked.json", marked)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-wasm-nofib-json", str(marked_path),
                "--id", "s",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertNotIn("wasmgc_nofib_summary", snap)
            self.assertIn("wasmgc_nofib_summary",
                          snap.get("synthetic_kernel_archive", {}))
            bad_prov = {
                "provenance": {
                    "provenance_mode": "canonical-hs-pipeline",
                    "canonical_source_sha256": "not-a-sha",
                    "same_argv": True,
                    "stdout_byte_identical": True,
                    "seeded_canary_passed": False,
                },
                "results": [{
                    "benchmark": "kernel-0", "category": "synthetic",
                    "ok": True, "status": "ok (byte-identical)",
                    "ratio_jvm_native": 1.12,
                }],
            }
            bad_path = _write_payload(tmp_path, "bad.json", bad_prov)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-nofib-json", str(bad_path),
                "--id", "s",
            ]), 2)

    def test_new_emitter_module_refused_by_lint(self) -> None:
        for rel in ("native-hs/WasmGcLiveWasiEmitter.hs",
                    "native-hs/LlvmPhaseBExpandedCorpus.hs",
                    "native-hs/synth/ClrLiveKernelsTier3.hs",
                    "native-hs/FooLiveBenchCorpus.hs"):
            matched = lint.is_synthetic_kernel_emitter(rel)
            self.assertIsNotNone(matched, msg=rel)
            findings = lint.scan_synthetic_kernel_emitters(
                Path(rel), rel)
            self.assertEqual(len(findings), 1)
            self.assertEqual(findings[0]["rule"],
                             "synthetic-kernel-emitter")
            self.assertIn("INV-TEST-004", findings[0]["message"])
        # Valid corpus-adjacent modules and other trees stay clean.
        for rel in ("native-hs/Collatz.hs",
                    "native-hs/LiveKernelNotes.md",
                    "jvm/WasmGcLiveWasiEmitter.hs",
                    "other/LiveKernels.hs"):
            self.assertIsNone(lint.is_synthetic_kernel_emitter(rel),
                              msg=rel)


class AuditViolationTests(unittest.TestCase):
    """INV-TEST-004 audit leg: unquarantined ratios flagged CRITICAL."""

    def _snapshot(self, quarantined: bool) -> dict:
        snap: dict = {
            "id": "s", "timestamp": "2026-11-25T00:00:00Z",
            "commit": "c", "label": "s",
            "cells": {
                "kernel00:default": {
                    "native_warm_ms": 1.0, "jvm_warm_ms": 2.0,
                    "warm_ratio": 2.0,
                    "clr_net10_warm_ratio": 1.12,
                    "clr_net10_warm_ms": 1.12,
                    "clr_net10_warm_native_ms": 1.0,
                    "note": "hand-emitted by ClrLiveKernelsTier3",
                },
            },
        }
        if quarantined:
            snap["cells"] = {}
            snap["synthetic_kernel_archive"] = {
                "clr_net10": {
                    "warm": {"geomean_ratio": 1.12, "resolved_cells": 1,
                             "total_cells": 39},
                    "cold": {"geomean_ratio": None},
                    "resolved_cells": 1, "total_cells": 39,
                    "sources": ["clr.json"],
                    "reasons": ["INV-TEST-004: hand-emitted synthetic "
                                "corpus markers ['ClrLiveKernels']"],
                },
            }
        return snap

    def test_unquarantined_synthetic_ratio_is_critical(self) -> None:
        findings = audit.detect_inv_test_004_provenance(
            self._snapshot(quarantined=False))
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["detector"], "A7")
        self.assertEqual(findings[0]["severity"], "CRITICAL")
        self.assertIn("INV-TEST-004", findings[0]["message"])
        self.assertEqual(findings[0]["backend"], "clr_net10")

    def test_quarantined_archive_is_clean(self) -> None:
        self.assertEqual(
            audit.detect_inv_test_004_provenance(
                self._snapshot(quarantined=True)), [])

    def test_marker_free_unprovenanced_snapshot_is_critical(self) -> None:
        # Retroactive-quarantine contract (INV-TEST-004): pre-gate
        # synthetic floats carry no emitter fingerprints, so the
        # detector fires on provenance, not on markers. A marker-free
        # snapshot with live non-JVM ratios and no canonical accept
        # provenance is CRITICAL (this is the Wave 29-39 leak shape).
        snap = self._snapshot(quarantined=False)
        snap["cells"]["kernel00:default"]["note"] = "canonical compile"
        findings = audit.detect_inv_test_004_provenance(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["detector"], "A7")
        self.assertEqual(findings[0]["severity"], "CRITICAL")
        self.assertEqual(findings[0]["backend"], "clr_net10")

    def test_accept_record_snapshot_is_clean(self) -> None:
        # Canonical accept provenance authorizes live head-to-head
        # rendering: a recorded "accept" verdict clears the detector.
        snap = self._snapshot(quarantined=False)
        snap["backend_provenance"] = {
            "clr_net10": [{
                "source": "clr-canonical.json",
                "verdict": "accept",
                "reason": "INV-TEST-004: canonical-hs-pipeline "
                          "provenance verified",
            }],
        }
        self.assertEqual(audit.detect_inv_test_004_provenance(snap), [])

    def test_run_audit_surfaces_a7(self) -> None:
        history = {"snapshots": [self._snapshot(quarantined=False)]}
        receipt = audit.run_audit(history, None, "ccc333",
                                  now="2026-11-25T00:00:00Z")
        by_detector = receipt["anomaly_counts"]["by_detector"]
        self.assertEqual(by_detector.get("A7"), 1)
        self.assertIn("CRITICAL",
                      receipt["anomaly_counts"]["by_severity"])


if __name__ == "__main__":
    unittest.main()
