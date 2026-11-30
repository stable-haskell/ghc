# SPDX-License-Identifier: Apache-2.0
"""INV-TEST-004 benchmark provenance guard triad (``+`` / ``-`` / regression).

Mechanical refusal audit for ``ingest_wave_results`` +
``perf_dashboard``: no benchmark payload carrying hand-emitted target
IR/bytecode kernels, mismatched ``.hs`` SHA-256 hashes, a missing
seeded canary, or non-identical stdout digests may ever ingest as a
head-to-head ``.hs``-compiler ratio.

regression: a valid canonical receipt (identical ``.hs`` bytes on both
sides, byte-identical stdout, passing 2-seed canary) ingests with its
ratio, and the dashboard per-cell proof accepts it. Fails pre-slice on
any mechanical-refusal regression (valid cells wrongly refused, or
proof bits silently skipped).

positive (+): a digest-pinned valid cell (matching per-side stdout
digests) ingests, and a matching per-cell provenance claim passes the
dashboard bench gate (valid general + boundary inputs across the
repaired guards).

negative (-): a native/target source-hash divergence, a missing or
failed seeded canary, divergent per-side stdout digests, and forbidden
hand-emitted emitter names (``WasmGcLiveWasiEmitter``,
``LlvmPhaseBExpandedCorpus*``, ``ClrLiveKernelsTier*``) are
deterministically refused fail-closed (no ratios, quarantine for
synthetic corpora, never silent misrender).
"""
from __future__ import annotations

import atexit
import hashlib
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
import perf_dashboard as dash
import run_canonical_multibackend as cmb

FORBIDDEN_EMITTERS = (
    "WasmGcLiveWasiEmitter",
    "LlvmPhaseBExpandedCorpusV2",
    "ClrLiveKernelsTier3",
)


def _make_suite(tmp: Path) -> tuple[Path, Path, Path, str]:
    """Minimal hermetic canonical suite; returns (root, manifest, src, sha)."""
    suite = tmp / "suite"
    family = suite / "tiny-bench"
    family.mkdir(parents=True)
    src = family / "Main.hs"
    src.write_text(
        "module Main where\nmain = print (sum [1..100 :: Int])\n",
        encoding="utf-8",
    )
    (family / "bench.json").write_text(
        json.dumps(
            {"id": "tiny-bench", "source": "Main.hs",
             "variants": ["default"]}
        ),
        encoding="utf-8",
    )
    manifest = suite / "manifest.json"
    manifest.write_text(
        json.dumps({"families": [{"id": "tiny-bench",
                                  "path": "tiny-bench"}]}),
        encoding="utf-8",
    )
    return suite, manifest, src, hashlib.sha256(
        src.read_bytes()).hexdigest()


_SHARED_TMP: tempfile.TemporaryDirectory | None = None
_SHARED_SUITE: tuple[Path, Path, Path, str] | None = None


def _shared_suite() -> tuple[Path, Path, Path, str]:
    """One read-only suite for the whole module.

    A single ``mkdtemp`` keeps this triad CPU-light (``<5s``) on a
    loaded host; every test only reads the shared sources.
    """
    global _SHARED_TMP, _SHARED_SUITE
    if _SHARED_SUITE is None:
        _SHARED_TMP = tempfile.TemporaryDirectory(
            prefix="perf-prov-guard-")
        atexit.register(_SHARED_TMP.cleanup)
        _SHARED_SUITE = _make_suite(Path(_SHARED_TMP.name))
    assert _SHARED_SUITE is not None
    return _SHARED_SUITE


def _paired_cell(src: Path, digest: str, **overrides: object) -> dict:
    """One valid canonical ``paired`` receipt cell for the tiny suite."""
    seed1 = 7
    seed2 = cmb.canary_seed(seed1)
    cell: dict = {
        "benchmark": "tiny-bench",
        "variant": "default",
        "target": "clr",
        "source": str(src),
        "status": cmb.STATUS_PAIRED,
        "native_source_sha256": digest,
        "target_source_sha256": digest,
        "canonical_source_sha256": digest,
        "same_argv": True,
        "stdout_byte_identical": True,
        "seeded_canary_passed": True,
        "seeded_canary_seeds": [seed1, seed2],
        "native_ms": 10.0,
        "target_ms": 15.0,
        "ratio_target_over_native": 1.5,
    }
    cell.update(overrides)
    return cell


def _receipt(cells: list[dict]) -> dict:
    return {
        "schema": ingest.RECEIPT_SCHEMA,
        "cells": cells,
        "counts": {"cells": len(cells)},
    }


class RegressionValidIngestTests(unittest.TestCase):
    """regression leg: the valid canonical path keeps ingesting."""

    def test_valid_canonical_receipt_ingests_with_ratio(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        doc, reason = ingest.ingest_receipt(
            _receipt([_paired_cell(src, digest)]), suite, manifest)
        self.assertIsNotNone(doc, msg=reason)
        assert doc is not None
        self.assertEqual(doc["cells"][0]["verdict"], "ok")
        self.assertAlmostEqual(
            doc["cells"][0]["ratio_target_over_native"], 1.5)
        self.assertEqual(
            doc["cells"][0]["canonical_source_sha256"], digest)

    def test_dashboard_per_cell_proof_accepts_valid_cell(self) -> None:
        _, _, src, digest = _shared_suite()
        ok, reason = dash._canonical_paired_proof_ok(
            _paired_cell(src, digest), {"tiny-bench:default": digest})
        self.assertTrue(ok, msg=reason)


class PositiveProvenanceTests(unittest.TestCase):
    """positive (+) leg: pinned valid claims are accepted."""

    def test_matching_stdout_digests_ingest(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        cell = _paired_cell(
            src, digest,
            native_stdout_sha256="a" * 64,
            target_stdout_sha256="a" * 64,
        )
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), suite, manifest)
        self.assertIsNotNone(doc, msg=reason)
        ok, proof_reason = dash._canonical_paired_proof_ok(
            cell, {"tiny-bench:default": digest})
        self.assertTrue(ok, msg=proof_reason)

    def test_dashboard_gate_accepts_matching_claim(self) -> None:
        suite, manifest, _, digest = _shared_suite()
        provenance = {
            "provenance_mode": "canonical-hs-pipeline",
            "canonical_source_sha256": {"tiny-bench:default": digest},
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
        }
        ok, reason = dash.verify_nonjvm_provenance(
            provenance, ["tiny-bench:default"],
            suite_root=suite, manifest_path=manifest)
        self.assertTrue(ok, msg=reason)
        verdict, gate_reason = dash.gate_nonjvm_bench_payload(
            {"provenance": provenance, "cells": []},
            ["tiny-bench:default"],
            suite_root=suite, manifest_path=manifest)
        self.assertEqual(verdict, "accept", msg=gate_reason)


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: corrupt claims refuse fail-closed."""

    def test_native_target_hash_mismatch_refused(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        cell = _paired_cell(src, digest,
                            target_source_sha256="0" * 64)
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), suite, manifest)
        self.assertIsNone(doc, msg="divergent hashes must not ingest")
        self.assertIn("INV-TEST-004", reason)
        self.assertIn("target_source_sha256", reason)
        ok, proof_reason = dash._canonical_paired_proof_ok(
            cell, {"tiny-bench:default": digest})
        self.assertFalse(ok, msg="dashboard must refuse divergence")
        self.assertIn("INV-TEST-004", proof_reason)

    def test_missing_seeded_canary_refused(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        missing = _paired_cell(src, digest)
        del missing["seeded_canary_passed"]
        doc, reason = ingest.ingest_receipt(
            _receipt([missing]), suite, manifest)
        self.assertIsNone(doc, msg="missing canary must not ingest")
        self.assertIn("seeded_canary_passed", reason)
        failed = _paired_cell(src, digest, seeded_canary_passed=False)
        doc, reason = ingest.ingest_receipt(
            _receipt([failed]), suite, manifest)
        self.assertIsNone(doc, msg="failed canary must not ingest")
        self.assertIn("seeded_canary_passed", reason)
        ok, proof_reason = dash._canonical_paired_proof_ok(
            failed, {"tiny-bench:default": digest})
        self.assertFalse(ok)
        self.assertIn("seeded_canary_passed", proof_reason)

    def test_stdout_digest_mismatch_refused(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        cell = _paired_cell(
            src, digest,
            native_stdout_sha256="a" * 64,
            target_stdout_sha256="b" * 64,
        )
        doc, reason = ingest.ingest_receipt(
            _receipt([cell]), suite, manifest)
        self.assertIsNone(
            doc, msg="divergent stdout digests must not ingest")
        self.assertIn("stdout", reason)
        ok, proof_reason = dash._canonical_paired_proof_ok(
            cell, {"tiny-bench:default": digest})
        self.assertFalse(ok)
        self.assertIn("stdout", proof_reason)

    def test_forbidden_emitter_names_refused(self) -> None:
        suite, manifest, src, digest = _shared_suite()
        for emitter in FORBIDDEN_EMITTERS:
            with self.subTest(emitter=emitter):
                markers = dash.payload_has_synthetic_markers(
                    {"note": f"hand-emitted by {emitter}"})
                self.assertTrue(markers, msg=emitter)
                verdict, gate_reason = dash.gate_nonjvm_bench_payload(
                    {"emitter": emitter, "cells": []}, [])
                self.assertEqual(verdict, "quarantine",
                                 msg=gate_reason)
                cell = _paired_cell(
                    src, digest,
                    note=f"hand-emitted by {emitter}")
                doc, reason = ingest.ingest_receipt(
                    _receipt([cell]), suite, manifest)
                self.assertIsNone(
                    doc, msg=f"{emitter} payload must not ingest")
                self.assertIn("INV-TEST-004", reason)


if __name__ == "__main__":
    unittest.main()
